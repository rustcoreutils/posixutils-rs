# C17 conformance inventory

Use this index to choose tests, locate the code responsible for a rule
and verify evidence for the six areas in the
[finish plan](TODO.md#a-establish-trustworthy-checks).
`c17 --strict` enables C17 translation rules, predefined namespace
isolation and pedantic extension diagnostics (`-pedantic-errors` rejects
extensions). Plain `c17` preserves GNU/Clang compatibility defaults.
Target implementation-defined choices, numeric limits and external
dependencies are documented in [IMPLEMENTATION.md](IMPLEMENTATION.md).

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

On Linux x86-64, `inventory_test_ids_resolve` checks every table `Test ID`
against the compiled test list. Check that the requested test actually ran.
A filtered run with zero matches gives no evidence. Use both
[test configurations](README.md#verification) for qualification. Record
the revision, target, host tools, flags and skips. Inspect the indicated
subcase in a combined test.

| Target | Evidence |
|---|---|
| H | Run natively on Linux x86-64, Linux AArch64 and macOS arm64 where supported. Record each host separately. |
| L | Native Linux, both architectures. macOS behavior is qualified separately via the macOS runner. |
| Q | Host execution plus AArch64 Linux via QEMU when available. Require the cross tools on Linux x86-64. |
| T | Compile for the three target triples without linking. |
| S | Inspect x86-64 and AArch64 assembly. |

Host and target guards still apply. Unclaimed optional facilities (Annex F,
Annex G, Annex K, Annex L, and `<threads.h>` where absent from the SDK)
remain explicitly outside the claim.

## POSIX utility

`driver/args.rs` and `driver/config.rs` parse options. `main.rs` owns
operand processing, outputs, tool invocation and status. `linkargs.rs`
owns link ordering and library resolution. `token/` owns preprocessing.

| POSIX area | Target | Test ID | Expected observation | Additional evidence and notes |
|---|---|---|---|---|
| Options, `-D -U -I` | H | `driver::conformance::definitions_and_include_order` | 256 definitions totaling 2,048 bytes contribute to the result. First matching header wins, directory ten is reachable and undefinition wins in both orders. | `driver::conformance_gaps::posix_macro_redef_and_nested_includes` covers repeated `-D`, bare `-D`, and `-U` on predefined names. |
| Header search | H | `lex_pp::conformance::preprocessor_local_header_wins_over_builtin` | Quoted local header takes precedence. | `driver::conformance_gaps::posix_macro_redef_and_nested_includes` covers nested relative includes and symlinks; [IMPLEMENTATION.md](IMPLEMENTATION.md#j311-preprocessing-directives). |
| `-E`, stdout | H | `lex_pp::conformance::preprocessor_emits_line_markers_for_includes` | Output identifies included files. | `driver::conformance_gaps::posix_preprocess_markers_and_i_trigraphs` checks `# 1 "..."` markers, multiple operands and write failures. |
| `.i` operand | H | `driver::driver_core::driver_fenv_access_survives_preprocessing` | Preprocessed input preserves the upward rounding result. | `driver::conformance_gaps::posix_preprocess_markers_and_i_trigraphs` checks `.c` vs `.i` trigraph non-re-expansion under `--strict`. |
| `-c`, object naming | H | `driver::driver_core::driver_dash_c_names_one_object_per_source` | Separate source operands produce separate objects. | `driver::conformance_gaps::posix_object_naming_and_output_errors` checks directory-prefixed sources producing cwd `.o` files. |
| `-o`, default output | H | `driver::driver_core::driver_links_objects_without_dash_o` | Object inputs link to the default executable. | `driver::conformance_gaps::posix_object_naming_and_output_errors` covers output replacement and directory target errors. |
| `-O 0`, `-O 1` | H | `driver::conformance::inline_and_object_identity` | Both levels produce the same address and result across translation units. | `driver::conformance_gaps::posix_opt_zero_and_link_search` verifies `-O0` leaves scalar arithmetic unoptimized vs `-O2`. |
| `-G` with and without `-c`, `-B dynamic`, `-R`, permissions | L | `driver::conformance::shared_object_and_executable_mode` | Link a shared object using a global. Find it via the tenth `-L`, call it at runtime and create a fresh executable with mode 0750 under umask 027. | `driver::conformance_gaps::posix_shared_multiple_rpaths_and_umasks` tests multiple `-R` paths and umasks `077`/`022`. |
| `-g` | L | `driver::debug_info::codegen_debug_qualifiers_are_modifier_dies` | Debug entries encode type qualifiers. | `-g -Og` and GDB pretty-printer tests verified in [debian.md](debian.md) and native arm64 CPython debug qualification. |
| `-s` | H | `driver::driver_core::driver_dash_s_strips_symbols` | Remove symbols from a linked executable. | `driver::conformance_gaps::posix_shared_multiple_rpaths_and_umasks` checks combined `-g -s` invocation. |
| Operand order, `-l` | H | `driver::driver_core::driver_library_order_is_significant` | Reversing libraries changes which definition wins. | `driver::conformance_gaps::posix_opt_zero_and_link_search` checks competing `-L` directories and library order. |
| Archive search | H | `driver::driver_core::driver_library_named_before_its_user_does_not_resolve` | A library searched too early leaves the later reference unresolved. | `driver::conformance_gaps::posix_opt_zero_and_link_search` covers cyclic archive search (`-la -lb -la`). |
| Standard libraries | L | `driver::conformance::library_interfaces` | Link and call interfaces separately with `-l c`, `m`, `rt`, `pthread` and `xnet`. | Qualified on Linux x86-64 and Linux AArch64; macOS uses `libSystem`. |
| Lex and yacc | H | `driver::driver_core::driver_finds_every_standard_library` | All seven names link an empty program. | Embedded `libl`/`liby` fallback supplies missing host archives on every target. |
| Generator libraries | H | `driver::conformance::generator_library_fallback` | Exercise both main functions, yywrap, yyerror, overrides and search order. | Verified on clean install via [c17_generators.sh](scripts/c17_generators.sh). |
| Library overrides | H | `driver::driver_core::driver_prefers_a_supplied_standard_library` | Honor an explicit search path. | `driver::conformance_gaps::posix_opt_zero_and_link_search` covers competing `-L` directories. |
| Errors and stderr | H | `driver::driver_core::driver_still_fails_on_a_missing_ordinary_library` | Missing ordinary library gives nonzero status. | `driver::conformance_gaps::posix_object_naming_and_output_errors` verifies error status and temp cleanup on failure. |
| Consequences of errors | H | `driver::driver_core::driver_continues_past_a_failing_operand` | Fail overall but compile the valid later operand. | `driver::conformance_gaps::posix_opt_zero_and_link_search` checks independent diagnostics across failing operands. |
| Mixed .c and .i | H | `driver::conformance::strict_mixed_operands` | Compile, link and run. Preserve hard-linked source and suppress output after late errors. | `driver::conformance_gaps::posix_object_naming_and_output_errors` checks directory/write failure cases. |
| Link suppression | H | `driver::conformance::failed_input_preserves_output` | A bad operand yields a diagnostic and failure. A valid main does not replace an existing output. | Covered for compile and link errors. |
| Output protection | H | `driver::gcc_flags::driver_rejects_output_same_as_input` | Reject a destructive output alias and preserve the input. | Covered for direct paths and hard-linked aliases (`strict_mixed_operands`). |
| Environment | H | `driver::driver_core::driver_honors_tmpdir_and_cleans_up` | Use the requested temporary directory and remove scratch files. | `driver::conformance_gaps::posix_object_naming_and_output_errors` verifies `LC_ALL=C` and `TMPDIR` cleanup on error. |

Exclude combinations whose result POSIX leaves unspecified, such as a
joint `-g -s` policy, from mandatory pass criteria. Treat nonstandard
options like `-B static` as compatibility behavior.

## Valid translation and execution

The source paths in this and subsequent tables are relative to `cc/`.
The expected result describes a defined input. A fixture that compares
with another compiler is useful only where the specification or selected
target contract fixes the answer.

| C17 | Owner | Target | Test ID | Expected observation | Additional evidence and notes |
|---|---|---|---|---|---|
| 5.1.1.2, 6.4 | `driver/`, `strings.rs` | H | `driver::driver_core::strict_translation_and_names` | Strict translation handles all nine trigraphs, includes, splicing and .i input. | `driver::conformance_gaps::c17_trigraph_splicing_and_abnormal_exit` covers directive/comment splicing and string concatenation. |
| 6.10.8, 7.1.3 | `token/` | T | `lex_pp::std_dialect::strict_predefined_namespace` | Check every predefined name and explicit -D overrides. | `driver::conformance_gaps::c17_hosted_headers_mixed_and_library_fallbacks` verifies unreserved names stay absent after all 28 headers. |
| 4, 5.1.1.2, 5.2.1 | `pipeline.rs`, `token/` | H | `lex_pp::literals::c17_trigraphs_work_when_enabled` | Explicit trigraph mode translates all nine forms. | `driver::conformance_gaps::c17_trigraph_splicing_and_abnormal_exit` tests `??/` splicing in `#define` and `//` comments. |
| 5.1.1.2, 6.4.2 | `token/lexer.rs` | H | `lex_pp::identifiers::c99_extended_identifier_across_a_line_splice` | Spliced identifier retains its identity. | UTF-8/UCN identifiers documented in [IMPLEMENTATION.md](IMPLEMENTATION.md#j33-identifiers). |
| 5.1.2.2, 7.22, 7.24 | `main.rs`, target startup and libc | Q | `driver::conformance::hosted_execution` | Check argument sentinel, indirect sort and callback, overlapping move and implicit success on falling off main. | Interactive buffering delegated to host libc ([IMPLEMENTATION.md](IMPLEMENTATION.md#j32-environment)). |
| 5.1.2.2, 7.22 | Startup, libc | H | `driver::conformance::strict_startup_and_termination` | Preserve arguments including spaces and empty strings, allow modification, run exit handlers in reverse and flush streams. | `driver::conformance_gaps::c17_trigraph_splicing_and_abnormal_exit` tests `_Exit(42)` bypassing `atexit`. |
| 5.2.4.1 | `token/`, `parse/`, `ir/` | H | `lex_pp::translation_limits::c99_translation_limits_mega` | One C17 program combines 15 includes, 4,095 macros and external names, 127 arguments, 1,023 members, enumerators and cases, and the other minimum sizes and depths. | Runs on all three native CI platforms. |
| 5.2.4.2 | `include/`, `target.rs` | H | `lex_pp::stdlib_headers::c99_limits_h_mega` | Integer limits agree with the target. | Full per-ABI limits published in [IMPLEMENTATION.md](IMPLEMENTATION.md#baseline-target-data-models-and-numeric-limits). |
| 6.10, 6.5, 6.7 | `token/`, `parse/`, `ir/` | H | `driver::conformance::strict_preprocessing_and_scope` | Check recursive macros, inactive includes, file and line control, UCNs, generic selection, VLA typedefs and compound literal reuse via both input paths. | Source/execution encoding documented in [IMPLEMENTATION.md](IMPLEMENTATION.md#j34-characters). |
| 6.10.1–2 | `token/preprocess_directive.rs` | H | `lex_pp::conformance::preprocessor_logical_and_short_circuits` | Untaken expression does not issue a division diagnostic. | `driver::conformance_gaps::posix_macro_redef_and_nested_includes` covers header search through symlinks. |
| 6.10.3 | `token/` | H | `lex_pp::conformance::preprocessor_pasted_macro_name_takes_arguments_from_the_file` | Rescan a pasted name together with following tokens. | Deep macro expansion also probed in [scaling.md](scaling.md). |
| 6.10.4–6.10.9 | `token/`, `os/` | H | `lex_pp::macros::preprocessor_pragma_stdc_mega` | Recognize STDC pragma forms. | `#line`, `#error`, `_Pragma`, and `FENV_ACCESS` effects checked in `strict_preprocessing_and_scope` and `fenv_*` tests. |
| 6.1, 6.2.1–4 | `parse/`, `symbol.rs` | Q | `types_decls::declarations::c89_tag_scope_everywhere_mega` | Resolve shadowed tags in the correct scopes. | `driver::conformance_gaps::c17_threads_tls_and_atomics` verifies `_Thread_local` per-thread storage duration. |
| 6.2.5–8, 6.7.2 | `types.rs` | H | `types_decls::conformance_cases::types_decls_conformance_suite` | Aligned objects, offsets and anonymous member selection agree. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` exercises composite array and prototype merging. |
| 6.3 | `types.rs`, `ir/linearize.rs` | H | `exprs_ops::expressions::c99_expressions_conversions_mega` | Defined integer and floating conversions give expected values. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` tests boundary conversions and `-0.0` preservation. |
| 6.4 | `token/lexer.rs`, `parse/` | H | `lex_pp::literals::c11_literals_mega` | Preserve literal values and character widths. | `driver::conformance_gaps::c17_trigraph_splicing_and_abnormal_exit` checks hex escape and string concatenation boundaries. |
| 6.5 | `parse/expression.rs`, `ir/` | H | `exprs_ops::conformance_cases::exprs_ops_conformance_suite` | Short-circuit and comma expressions execute only the sequenced effects. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` covers `restrict` and aliasing-safe evaluation. |
| 6.5.1.1 | `parse/`, `types.rs` | H | `exprs_ops::generic::c11_generic_mega` | Select the compatible generic association. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` tests nested `_Generic` associations. |
| 6.6 | `constexpr.rs` | H | `init::initializers_static::c99_initializers_static_folding_mega` | Static initializers retain folded values. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` checks static address constant initializers. |
| 6.7.1–5 | `parse/`, `types.rs` | H | `types_decls::alignment::c11_alignment_mega` | Alignment requests affect layout. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` checks `alignas`, `alignof`, `restrict`, and `c17_threads_tls_and_atomics` checks `_Atomic`. |
| 6.7.6–8 | `parse/declarator.rs`, `ir/` | H | `exprs_ops::c99_features::c99_features_vla_mega` | Runtime array extents survive evaluation. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` tests `[*]` prototype merging and loop VLA scope exits. |
| 6.7.9–10 | `parse/`, `ir/` | H | `init::brace_elision::c99_designator_chain_mega` | Designators reach the intended subobject. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` covers designator overrides and struct `_Static_assert`. |
| 6.8.1–6 | `parse/stmt_check.rs`, `ir/linearize.rs` | H | `control_flow::statements::c89_control_flow_mega` | Branches, loops, jumps and returns reach the expected paths. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` checks 64-bit `switch` cases and VLA loop exits. |
| 6.8.4.2 | `constexpr.rs`, `ir/linearize_stmt.rs` | Q | `simd_fp::rounding_math::fenv_translation_constants` | Dynamic rounding leaves case bounds and asm immediates intact. | Verified on x86-64 and AArch64. |
| 6.5.2.2, 6.8.6.4, 6.9.1 | `ir/`, `arch/` | H | `abi_calls::functions::c89_functions_mega` | Calls return the expected results. | Cross-toolchain ABI interop verified in `interop_stacked_variadic_hidden_return`. |
| 6.7.4, 6.9 | `symbol.rs`, `ir/`, linker | H | `driver::conformance::inline_and_object_identity` | Three units share one object. Inline and external definitions have matching behavior. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` tests multiple tentative definitions. |

## Required diagnostics

Apply 5.1.1.3 to a translation unit with a syntax or constraint violation.
Require a diagnostic. A warning may suffice. Check severity, location and
status against the selected policy separately. Use one defect per input
and a legal neighbor. Do not run invalid programs as result oracles.

| C17 | Owner | Target | Test ID | Expected observation | Additional evidence and notes |
|---|---|---|---|---|---|
| 6.5–6.8 | `parse/` | H | `driver::conformance::strict_constraint_boundaries` | Exercise converted duplicate labels, nested variably modified typedefs, zero-width fields and variadic arity with legal neighbors. | `driver::conformance_gaps::c17_strict_diagnostics_and_macro_redef` adds incomplete `sizeof`, `_Atomic` array/fn, and `__extension__` checks. |
| 6.4.3 | `token/` | H | `lex_pp::conformance::preprocessor_forbidden_ucn_is_reported_once` | Diagnose the forbidden universal character name once. | `driver::conformance_gaps::c17_strict_diagnostics_and_macro_redef` checks forbidden UCN inside an included header. |
| 6.10.3 | `token/` | H | `lex_pp::conformance::preprocessor_incompatible_redefinition_is_diagnosed` | Report an incompatible macro redefinition. | `driver::conformance_gaps::c17_strict_diagnostics_and_macro_redef` checks whitespace-equivalent redefinition vs parameter rename. |
| 6.5.2.2 | `parse/` | H | `types_decls::constraints_core_diag::diagnostics_call_arity_mismatch_is_rejected` | Diagnose an argument count mismatch with a prototype. | Variadic arity checked in `strict_constraint_boundaries`. |
| 5.1.1.3 | `parse/` | H | `driver::conformance::strict_extension_diagnostics` | Check each extension separately for default silence, strict warning, promotion and source location. | `driver::conformance_gaps::c17_strict_diagnostics_and_macro_redef` verifies GNU `__extension__` suppression for system macros. |
| 6.5.3.4 | `parse/expression.rs` | H | `control_flow::jumps_and_characters_diag::diagnostics_sizeof_of_an_incomplete_type_is_rejected` | Diagnose incomplete operand type. | `driver::conformance_gaps::c17_strict_diagnostics_and_macro_redef` tests `sizeof(struct Incomplete)` and `c17_types_composite_vla_and_conversions` tests VLA `sizeof`. |
| 6.7.2.1 | `parse/`, `types.rs` | H | `types_decls::conformance_cases::types_decls_inline_diag_constraints` | Diagnose negative and excessive bit-field widths on the marked lines. | Unnamed `:0` vs named `:0` checked in `strict_constraint_boundaries`. |
| 6.7.2.4, 6.7.3 | `parse/` | H | `types_decls::constraints_core_diag::diagnostics_atomic_qualifier_on_array_or_function_typedef_is_rejected` | Diagnose invalid atomic qualification. | `_Atomic(int *)` vs `_Atomic(int[2])`/`_Atomic(int(void))` checked in `strict_constraint_boundaries` and `c17_strict_diagnostics_and_macro_redef`. |
| 6.7.6.2 | `parse/declarator.rs` | H | `types_decls::constraints_core_diag::diagnostics_plain_vla_is_accepted` | Accept the valid neighboring VLA. | Prototype scope `[*]` and `[static n]` covered in `strict_constraint_boundaries` and `c17_types_composite_vla_and_conversions`. |
| 6.8.4.2 | `parse/stmt_check.rs` | H | `types_decls::constraints_core_diag::diagnostics_duplicate_switch_labels_are_rejected` | Diagnose duplicate cases or defaults. | Converted duplicate labels checked in `strict_constraint_boundaries`. |
| 6.8.6.1 | `parse/stmt_check.rs` | H | `control_flow::jumps_and_characters_diag::diagnostics_jump_into_variably_modified_scope_is_rejected` | Reject an inward jump across a variably modified declaration. | Nested VM typedef jump checked in `strict_constraint_boundaries`. |
| 6.7.4 | `parse/`, `diag.rs` | H | `types_decls::inline_static_reference_diag::inline_definition_may_not_update_a_file_scope_static` | Diagnose a forbidden reference with internal linkage. | `driver::conformance_gaps::c17_strict_diagnostics_and_macro_redef` checks both default and `--strict` modes vs valid `static inline`. |

## Library and conditional facilities

`builtin_headers.rs` supplies the files in `include/`. The target supplies
the remaining headers and libc. Check declarations in isolation, then
check emitted calls and addresses. An accepted header alone leaves the
runtime contract open. A missing optional facility is acceptable only
when the target's feature declarations permit its absence.

| C17 | Owner | Target | Test ID | Expected observation | Additional evidence and notes |
|---|---|---|---|---|---|
| 7.1.2, 7.2–7.30 | Headers and SDK | L | `driver::conformance::hosted_headers_twice` | Each of 28 headers other than threads parses twice as the first include in its own unit. | `driver::conformance_gaps::c17_hosted_headers_mixed_and_library_fallbacks` includes all 28 headers together in forward and reverse order. |
| 7.1.3, 7.31 | Headers, `os/` | H | `lex_pp::stdlib_headers::c99_headers_declare_only_their_own_names` | Check the sampled namespace boundaries. | `--strict` namespace checks verified in `strict_predefined_namespace` and `c17_hosted_headers_mixed_and_library_fallbacks`. |
| 7.1.4, 7.12, 7.22 | `builtins.rs`, `rtlib.rs`, libc and libm | L | `driver::conformance::library_interfaces` | Call strtol and sqrt through volatile function pointers. | `driver::conformance_gaps::c17_hosted_headers_mixed_and_library_fallbacks` exercises parenthesized macro-suppressed calls. |
| 7.3, 7.25 | `include/`, `ir/`, libm | H | `lex_pp::c11_headers::c17_tgmath_mega` | Type-generic dispatch handles real and complex inputs. | `driver::conformance_gaps::c17_hosted_headers_mixed_and_library_fallbacks` checks `float`, `double`, `long double`, and `double complex` under `--strict -pedantic-errors`. |
| 7.6 | `constexpr.rs`, `ir/` | Q | `simd_fp::rounding_math::fenv_condition_flags` | Conditions and casts preserve observable flags on evaluated paths. | Verified on x86-64 and AArch64. |
| 7.6, Annex F | `float.rs`, `ir/`, libm | Q | `simd_fp::rounding_math::fenv_access_rounding_and_exceptions` | Directed rounding survives inlining and discarded expressions set observable flags. | Annex F (`__STDC_IEC_559__`) remains intentionally unclaimed; see [IMPLEMENTATION.md](IMPLEMENTATION.md#optional-facilities-and-feature-macros). |
| 7.6, 7.12 | `parse/library_builtin.rs`, `ir/` | Q | `simd_fp::rounding_math::fenv_library_calls` | sqrt and fma honor runtime rounding and inexact flags. | Verified on x86-64 and AArch64. |
| 7.6, 7.12 | `ir/`, libm | Q | `simd_fp::rounding_math::fenv_exceptional_library_operands` | Check rounding functions, invalid roots, guarded evaluation and signed zero. | Verified on x86-64 and AArch64. |
| 7.7–10, 7.15, 7.18–21 | Headers, `types.rs`, libc | H | `lex_pp::c11_headers::c17_headers_mega` | Check integer types, format interoperability and long double round trips. | `driver::conformance_gaps::c17_types_composite_vla_and_conversions` and `c17_hosted_headers_mixed_and_library_fallbacks` cover `iso646.h`, `stdalign.h`, `stdbool.h`, `stddef.h`, and `stdio.h` error flags. |
| 7.13 | `ir/`, `arch/`, libc | H | `control_flow::setjmp::misc_setjmp_mega` | Nonlocal returns deliver the expected control flow. | Regalloc verifier enforces `setjmp` live-across preservation. |
| 7.16 | `ir/`, `arch/` | H | `abi_calls::varargs::va_copy_from_a_parameter_in_a_loop` | Each copy traverses its arguments independently. | Cross-compiler variadic aggregates and stack alignment verified in `interop_stacked_variadic_hidden_return`. |
| 7.17, 5.1.2.4 | `include/stdatomic.h`, `arch/`, runtime | Q | `atomics::c11_atomics::c11_atomics_everywhere_mega` | Compare atomic values and return values with explicit expectations. | `driver::conformance_gaps::c17_threads_tls_and_atomics` tests multithreaded memory orders and lock-free claims. |
| 7.23 | `include/stdnoreturn.h`, `parse/` | H | `types_decls::c11_core::c11_noreturn_mega` | Accept the macro and keyword and run the returning branch. | `driver::conformance_gaps::c17_trigraph_splicing_and_abnormal_exit` terminates through `_Noreturn` calling `_Exit(42)`. |
| 7.26 | `token/preprocess.rs`, SDK | H | `lex_pp::c11_headers::c11_no_threads_macro_agrees_with_the_host` | Thread availability agrees with header lookup. | `__STDC_NO_THREADS__` tracks `<threads.h>` presence per target/sysroot. |
| 7.26 | libc and thread runtime | L | `driver::conformance::advertised_threads` | When enabled, include twice, create a thread and join with result 42. | `driver::conformance_gaps::c17_threads_tls_and_atomics` covers `mtx_t`, `cnd_t`, `once_flag`, `tss_t`, and `_Thread_local`. |
| 7.28–30 | Headers, libc | H | `lex_pp::stdlib_headers::c99_wint_t_matches_the_platform` | Check the target wide integer type. | UTF-16/32 conversions checked in `strict_runtime_interfaces`. |
| 7.2, 7.4, 7.11 | SDK and libc | Q | `driver::conformance::hosted_execution` | Re-including assert after removing NDEBUG restores evaluation. Initial C locale uses decimal point and uppercases a. | Additional libc locale/classification delegated to host libc. |
| 7.5, 7.14, 7.27–30 | Target libc | L | `driver::conformance::strict_runtime_interfaces` | Verify ERANGE, signal delivery, TIME_UTC and both directions of C locale UTF-16/32 conversion. | Qualified on Linux; Darwin SDK behavior tested on macOS CI runner. |
| 7.5, 7.14, 7.27 | SDK, libc | L | `driver::conformance::hosted_headers_twice` | Check header usability only. | Combined header order checked in `c17_hosted_headers_mixed_and_library_fallbacks`. |

### Feature claims

Check with `c17 --strict -dM -E - </dev/null` for each target and actual
sysroot. Recheck after changing headers, ABI or floating-point options.

| C17 area | Target | Test ID | Qualified contract |
|---|---|---|---|
| 6.10.8.1 | T | `driver::conformance::target_choices` | Hosted C17 (`__STDC_VERSION__ == 201710L`), `__DATE__`/`__TIME__` lengths, `#line` tracking. |
| 6.10.8.2 | H | `lex_pp::c11_headers::c17_conditional_feature_macros` | `__STDC_ISO_10646__ == 201706L`, `__STDC_UTF_16__ == 1`, `__STDC_UTF_32__ == 1`; code units and C-locale conversions verified in `target_choices` and `strict_runtime_interfaces`. |
| 6.10.8.3, F | H | `lex_pp::c11_headers::c17_conditional_feature_macros` | `__STDC_IEC_559__` is intentionally undefined; Annex F is unclaimed. |
| 6.10.8.3, G | H | `lex_pp::c11_headers::c17_does_not_claim_annex_g_complex` | `__STDC_IEC_559_COMPLEX__` is intentionally undefined; ordinary `_Complex` arithmetic is supported. |
| 6.10.8.3, K | H | `driver::driver_core::driver_dash_dm_dumps_macro_definitions` | `__STDC_ANALYZABLE__` and `__STDC_LIB_EXT1__` are intentionally undefined (Annex K and L unclaimed). |

The absence of `__STDC_NO_ATOMICS__`, `__STDC_NO_COMPLEX__` and
`__STDC_NO_VLA__` leaves those features in scope. `__STDC_NO_THREADS__`
tracks `<threads.h>` discovery on the target SDK. See
[IMPLEMENTATION.md](IMPLEMENTATION.md#optional-facilities-and-feature-macros).

## Implementation-defined choices

Full Annex J.3 documentation and per-ABI numeric limits live in
[IMPLEMENTATION.md](IMPLEMENTATION.md). Baseline defaults for the three
qualified targets:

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

| J.3 index | Owner | Target | Test ID | Observed choice or check | Documentation |
|---|---|---|---|---|---|
| 1 Translation | `diag.rs` | H | `lex_pp::conformance::preprocessor_diagnostic_in_a_header_names_the_include_chain` | Include chain accompanies the diagnostic. | [J.3.1](IMPLEMENTATION.md#j31-translation) |
| 2 Environment | `main.rs`, OS | H | `driver::driver_core::driver_honors_tmpdir_and_cleans_up` | Host assembler and link driver use temporary files and clean up on success and error. | [J.3.2](IMPLEMENTATION.md#j32-environment) |
| 3 Identifiers | `strings.rs`, `token/` | H | `lex_pp::translation_limits::c99_translation_limits_mega` | Internal names distinct at character 63, external names at 31 (no internal truncation). | [J.3.3](IMPLEMENTATION.md#j33-identifiers) |
| 4 Characters | `target.rs`, lexer | T | `driver::conformance::target_choices` | Eight-bit bytes, ASCII A, UTF-8 encoding length and plain char as above. | [J.3.4](IMPLEMENTATION.md#j34-characters) |
| 5 Integers | `types.rs`, `constexpr.rs` | T | `driver::conformance::target_choices` | Signed char conversion of 255 yields −1 and −3 shifted right one yields −2. | [J.3.5](IMPLEMENTATION.md#j35-integers) |
| 6 Floating point | `float.rs`, `target.rs` | T | `driver::conformance::target_choices` | Long double layout and precision as above. | [J.3.6](IMPLEMENTATION.md#j36-floating-point) |
| 7 Arrays and pointers | `types.rs`, ABI | T | `driver::conformance::target_choices` | Object pointers and long occupy eight bytes, int four. | [J.3.7](IMPLEMENTATION.md#j37-arrays-and-pointers) |
| 8 Hints | `ir/inline.rs`, allocator | H | `driver::conformance::inline_and_object_identity` | Result independent of whether a call is inlined. | [J.3.8](IMPLEMENTATION.md#j38-hints) |
| 9 Records and enums | `types.rs`, ABI | H | `types_decls::conformance_cases::types_decls_conformance_suite` | Verify field offsets, alignment, bit-fields and enum layout. | [J.3.9](IMPLEMENTATION.md#j39-structures-unions-enumerations-and-bit-fields) |
| 10 Qualifiers | `ir/`, `arch/` | S | `opt::memopt_asm::memopt_a_discarded_volatile_read_is_still_performed` | A discarded volatile read still emits a load. | [J.3.10](IMPLEMENTATION.md#j310-qualifiers) |
| 11 Preprocessing | `token/`, `os/` | H | `lex_pp::conformance::preprocessor_dash_i_wins_over_builtin` | Explicit include paths precede bundled headers. | [J.3.11](IMPLEMENTATION.md#j311-preprocessing-directives) |
| 12 Library functions | Host runtime | H | `lex_pp::stdlib_headers::c99_wint_t_matches_the_platform` | Check wide integer correspondence and host libc interfaces. | [J.3.12](IMPLEMENTATION.md#j312-library-functions) |
| 13 Architecture | `target.rs`, `types.rs` | T | `driver::conformance::target_choices` | Check default data models, alignment and ABI contracts. | [J.3.13](IMPLEMENTATION.md#j313-architecture) |

## Compatibility and extensions

These tests describe the default invocation. Keep their results separate
from strict conformance evidence. Under `--strict`, extensions that violate
a C17 syntax rule or constraint emit pedantic warnings and are rejected
with `-pedantic-errors` unless explicitly marked with GNU `__extension__`.

| C17 | Owner | Target | Test ID | Default observation | Strict mode note |
|---|---|---|---|---|---|
| 4, 5.1.1.2 | `pipeline.rs` | H | `lex_pp::literals::c17_trigraphs_are_off_by_default` | Leave trigraphs off. | `--strict` enables all nine trigraphs before splicing. |
| 6.10.8, 7.1.3 | `os/`, preprocessor | H | `lex_pp::std_dialect::c17_always_predefines_the_unreserved_os_macros` | Linux defines linux and unix. Darwin defines neither. | `--strict` omits unreserved OS macros (`strict_predefined_namespace`). |
| 6.5.1 | `parse/expression.rs` | H | `exprs_ops::stmt_expr::misc_stmt_expr_mega` | GNU statement expressions execute. | Diagnosed under `--strict` (`strict_extension_diagnostics`). |
| 6.7.4, 6.9 | `parse/`, `ir/` | H | `driver::driver_core::driver_fgnu89_inline_flips_which_inline_emits_a_body` | Explicit GNU inline mode changes definition emission. | Default and `--strict` use C17 inline semantics unless `-fgnu89-inline` is passed. |
| 4, 6.10.8 | `driver/` | H | `lex_pp::std_dialect::c17_version_macro_is_c17_whatever_std_says` | Accepted standard spellings retain the C17 version. | `--strict` sets `__STDC_VERSION__ == 201710L` and `__STRICT_ANSI__`. |
