//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Turning parsed driver `Args` into target, preprocessor, codegen, and
// thread-local switch configuration (shared between `c17` and `test_compile`).
//

use gettextrs::{gettext, gettext_args};

use super::args::Args;
use crate::builtins;
use crate::diag;
use crate::f_options;
use crate::float;
use crate::machine;
use crate::pipeline;
use crate::prefix_map::PrefixMap;
use crate::target::{self, Os, Target};
use crate::target_attr;
use crate::token::{self, PreprocessConfig};

/// The resolved target, `-f` code options, and any non-fatal driver warnings
/// (such as deprecated `-msign-return-address=` notices) produced while
/// validating an invocation.
pub struct ResolvedTarget {
    pub target: Target,
    pub code: f_options::CodeOptions,
    pub warnings: Vec<String>,
}

/// Apply the thread-local diagnostic switches implied by `args`.
///
/// Shared between `main.rs` and `test_compile.rs` so both toggle the exact
/// same switches in the exact same order.
pub fn apply_thread_switches(args: &Args) {
    let warning_options: Vec<&str> = args
        .strict
        .then_some("pedantic")
        .into_iter()
        .chain(args.warnings.iter().map(String::as_str))
        .collect();
    diag::begin_invocation(
        args.no_warnings,
        args.fpermissive,
        !args.fno_diagnostics_show_option,
        &warning_options,
    );
}

/// Whether the output is a shared object (`-G` or `-shared`/`--shared`).
pub fn producing_shared(args: &Args) -> bool {
    args.shared || args.shared_object
}

/// The position independence this compilation generates code with, and its
/// `__PIC__`/`__PIE__` macros describe: the last of the `-fpic` family, or
/// the target's default.
pub fn position_independence(args: &Args, target: &Target) -> target::PositionIndependence {
    args.pic_flag
        .unwrap_or_else(|| target::PositionIndependence::target_default(target))
}

/// The system header search this invocation asked for.
pub fn system_search(args: &Args) -> token::preprocess::SystemSearch<'_> {
    token::preprocess::SystemSearch {
        iquote: &args.iquote_paths,
        sysroot: args.sysroot.as_deref(),
        isystem: &args.isystem_paths,
        idirafter: &args.idirafter_paths,
        no_std_inc: args.no_std_inc,
    }
}

/// The preprocessor's options from the command line, as every operand that
/// is preprocessed is given them.
pub fn preprocess_config<'a>(args: &'a Args, target: &Target) -> PreprocessConfig<'a> {
    PreprocessConfig {
        language: token::lexer::LexerMode::C,
        defines: &args.defines,
        undefines: &args.undefines,
        include_paths: &args.include_paths,
        search: system_search(args),
        no_std_inc: args.no_std_inc,
        no_builtin_inc: args.no_builtin_inc,
        trigraphs: args.strict || args.trigraphs,
        preprocessed: false,
        comments: args.comments(),
        pre_includes: &args.pre_includes,
        imacros: &args.imacros,
        undef: args.undef,
        dump_macros: args.dump_macros,
        // Only `-E` writes the text the directives are carried into.
        keep_definitions: args.dump_definitions && args.preprocess_only,
        collect_dependencies: args.wants_dependencies(),
        preprocess_only: args.preprocess_only,
        optimization: args.optimization(),
        position: position_independence(args, target),
        isa: target::X86Isa::from_flags(&args.mflags),
        cf_protection: args.cf_protection.unwrap_or_default(),
        exceptions: args.unwind_tables().exceptions(),
        cfi: args.unwind_tables().cfi(target, args.debug > 0),
        macro_prefix_map: args.prefix_maps().macros,
        compile_time: None,
    }
}

/// Build `pipeline::CodegenOptions` from parsed driver `args` and resolved
/// `target`/`code`.
pub fn codegen_options<'a>(
    args: &'a Args,
    target: &Target,
    source_name: &'a str,
    debug_prefix_map: &'a PrefixMap,
    mut code: f_options::CodeOptions,
) -> pipeline::CodegenOptions<'a> {
    code.shape.keep_frame_pointer = args.keep_frame_pointer
        || args
            .mflags
            .iter()
            .rev()
            .find_map(|flag| match flag.as_str() {
                "-mno-omit-leaf-frame-pointer" => Some(true),
                "-momit-leaf-frame-pointer" => Some(false),
                _ => None,
            })
            .unwrap_or(false);
    let position = position_independence(args, target);
    let tls = target::TlsPolicy {
        shared_code: producing_shared(args) || position.is_shared_code(),
        floor: args.tls_model.unwrap_or_default(),
    };
    pipeline::CodegenOptions {
        optimization: args.optimization(),
        math_errno: !args.fno_math_errno,
        debug: args.debug > 0,
        trapping_math: !args.fno_trapping_math,
        fp_rounding: if args.frounding_math {
            float::FpRounding::Dynamic
        } else {
            float::FpRounding::ToNearest
        },
        default_visibility: args
            .default_visibility
            .as_deref()
            .and_then(token::preprocess::SymbolVisibility::from_word),
        tls,
        pic: producing_shared(args) || position.is_pic(),
        semantic_interposition: !args.fno_semantic_interposition,
        layout: target::ObjectLayout {
            function_sections: args.ffunction_sections,
            data_sections: args.fdata_sections,
            common: args.fcommon,
            plt: !args.fno_plt,
        },
        cfi: args.unwind_tables().cfi(target, args.debug > 0),
        exceptions: args.unwind_tables().exceptions(),
        verbose_asm: args.verbose_asm,
        cf_protection: args.cf_protection.unwrap_or_default(),
        stack_clash: args.stack_clash.then(|| args.stack_clash_params()),
        profiling: args
            .profile
            .then(|| target::Profiling::from_flags(&args.mflags)),
        stack_protector: target::StackProtection {
            level: args.stack_protector.unwrap_or_default(),
            buffer_size: args
                .ssp_buffer_size
                .unwrap_or(target::StackProtection::DEFAULT_BUFFER_SIZE),
        },
        source_name,
        debug_prefix_map,
        code,
    }
}

/// Refuse the `-m` flags that ask for code c17 does not generate.
pub fn validate_machine_flags(flags: &[String], target: &Target) -> Result<(), Vec<String>> {
    // Options the other architecture's gcc driver does not know at all.
    let foreign = |f: &str| match target.arch {
        target::Arch::Aarch64 => {
            let own = f == "-mgeneral-regs-only"
                || f.starts_with("-mcmodel=")
                || f.starts_with("-mharden-sls=")
                || f.starts_with("-mstack-protector-guard");
            !own && (target::is_isa_flag(f)
                || machine::X86Options::owns(f)
                || matches!(f, "-msse2avx" | "-mvzeroupper" | "-mno-vzeroupper"))
        }
        target::Arch::X86_64 => {
            f.starts_with("-mbranch-protection=") || f.starts_with("-msign-return-address=")
        }
    };
    if let Some(flag) = flags.iter().find(|f| foreign(f)) {
        return Err(vec![format!(
            "{} '{}'",
            gettext("error: unrecognized command-line option"),
            flag
        )]);
    }
    if target.arch == target::Arch::X86_64 {
        if let Some(flag) = flags.iter().find(|f| target::is_unsupported_isa_flag(f)) {
            return Err(vec![format!(
                "error: unsupported option '{}' (AVX/FMA extensions are not supported)",
                flag
            )]);
        }
    }
    machine::check_tls_dialect(flags, target.arch)?;
    for flag in flags {
        for (prefix, allow_generic) in [("-march=", false), ("-mtune=", true), ("-mcpu=", true)] {
            if let Some(val) = flag.strip_prefix(prefix) {
                let valid = match target.arch {
                    target::Arch::X86_64 => target_attr::is_valid_x86_cpu(val, allow_generic),
                    target::Arch::Aarch64 => {
                        if prefix == "-march=" {
                            target_attr::is_valid_aarch64_arch(val)
                        } else {
                            target_attr::is_valid_aarch64_cpu(val)
                        }
                    }
                };
                if !valid {
                    return Err(vec![format!(
                        "error: bad value '{}' for '{}' switch",
                        val, prefix
                    )]);
                }
            }
        }
    }
    let accepted = |flag: &str| {
        flag.starts_with("-march=")
            || flag.starts_with("-mtune=")
            || flag.starts_with("-mcpu=")
            || match target.arch {
                target::Arch::X86_64 => {
                    target::is_isa_flag(flag)
                        || machine::X86Options::owns(flag)
                        || matches!(
                            flag,
                            "-m64"
                                | "-msse2avx"
                                | "-mvzeroupper"
                                | "-mno-vzeroupper"
                                | "-mfpmath=sse"
                                | "-mlong-double-80"
                                | "-mtls-dialect=gnu"
                                | "-mtls-dialect=gnu2"
                                | "-mprefer-vector-width=none"
                                | "-mprefer-vector-width=128"
                                | "-mprefer-vector-width=256"
                                | "-mprefer-vector-width=512"
                        )
                        || target::Profiling::MACHINE_FLAGS.contains(&flag)
                }
                target::Arch::Aarch64 => {
                    matches!(
                        flag,
                        "-mabi=lp64" | "-mlittle-endian" | "-mcmodel=small" | "-mtls-dialect=desc"
                    ) || flag.starts_with("-mbranch-protection=")
                        || flag.starts_with("-msign-return-address=")
                }
            }
            || matches!(
                flag,
                "-mno-omit-leaf-frame-pointer" | "-momit-leaf-frame-pointer"
            )
            || (target.os == Os::MacOS && flag.starts_with("-mmacosx-version-min="))
    };
    let refused: Vec<String> = flags
        .iter()
        .filter(|f| !accepted(f))
        .map(|flag| format!("{}: {}", gettext("unsupported machine flag"), flag))
        .collect();
    if refused.is_empty() {
        Ok(())
    } else {
        Err(refused)
    }
}

/// x86-64's machine options (`machine::X86Options`), refused in gcc's words
/// where gcc refuses them, alone or beside the rest of the command line.
pub fn resolve_x86_options(
    args: &Args,
    target: &Target,
) -> Result<machine::X86Options, Vec<String>> {
    let options = machine::X86Options::from_flags(&args.mflags, target.os == Os::MacOS)?;
    let pic = producing_shared(args) || position_independence(args, target).is_pic();
    let cf_return = args.cf_protection.unwrap_or_default().ret;
    let conflicts = options.conflicts(pic, cf_return);
    if !conflicts.is_empty() {
        return Err(conflicts);
    }
    Ok(options)
}

/// aarch64's `-mbranch-protection=`, returning both the resolved protection
/// and any deprecation warnings (`-msign-return-address=`).
pub fn resolve_branch_protection(
    flags: &[String],
    target: &Target,
) -> Result<(target::BranchProtection, Vec<String>), String> {
    let mut warnings = Vec::new();
    for flag in flags {
        if flag.starts_with("-msign-return-address=") {
            warnings.push(gettext_args("switch '{0}' is no longer supported", &[flag]));
        }
    }
    let protection = target::BranchProtection::from_flags(flags)?;
    if protection.protects() && target.os == Os::MacOS {
        let value = flags
            .iter()
            .rev()
            .find_map(|f| f.strip_prefix("-mbranch-protection="))
            .unwrap_or_default();
        return Err(gettext_args(
            "'-mbranch-protection={0}' is not supported for this target",
            &[value],
        ));
    }
    Ok((protection, warnings))
}

/// Refuse what `-fcf-protection`, `-pg`, and stack-clash `--param`s cannot do
/// on `target`.
pub fn validate_instrumentation(args: &Args, target: &Target) -> Result<(), Vec<String>> {
    let cf = args.cf_protection.unwrap_or_default();
    let mut errors = Vec::new();
    if target.arch == target::Arch::Aarch64 {
        errors.extend(args.stack_clash_params().aarch64_errors());
    }
    if !cf.supported_on(target) {
        errors.push(gettext_args(
            "'-fcf-protection={0}' is not supported for this target",
            &[cf.level()],
        ));
    }
    if args.profile && target.os == Os::MacOS {
        errors.push(gettext("'-pg' is not supported for this target"));
    }
    if args.profile && args.omit_frame_pointer && !args.preprocess_only {
        errors.push(gettext("-pg and -fomit-frame-pointer are incompatible"));
    }
    let pic = producing_shared(args) || position_independence(args, target).is_pic();
    if target.arch == target::Arch::X86_64 && pic && target::Profiling::from_flags(&args.mflags).nop
    {
        errors.push(gettext("'-mnop-mcount' is not implemented for '-fPIC'"));
    }
    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors
            .into_iter()
            .map(|e| format!("{}: {}", gettext("error"), e))
            .collect())
    }
}

/// Resolve and configure `Target` + `f_options::CodeOptions` from `args`,
/// applying freestanding builtin switches when `-ffreestanding` is active.
pub fn resolve_target(args: &Args) -> Result<ResolvedTarget, Vec<String>> {
    let mut target = if let Some(ref triple) = args.target {
        Target::from_triple(triple)
            .ok_or_else(|| vec![format!("{}: {}", gettext("unsupported target"), triple)])?
    } else {
        Target::host()
    };

    for arch_name in &args.arch_flags {
        let matches_target = match target.arch {
            target::Arch::X86_64 => arch_name == "x86_64",
            target::Arch::Aarch64 => matches!(arch_name.as_str(), "arm64" | "aarch64"),
        };
        if !matches_target {
            return Err(vec![format!(
                "error: unsupported or conflicting '-arch {}' for target '{}'",
                arch_name,
                target.gcc_triple()
            )]);
        }
    }

    validate_machine_flags(&args.mflags, &target)?;
    validate_instrumentation(args, &target)?;

    let mut warnings = Vec::new();
    if target.arch == target::Arch::X86_64 {
        target.x86_isa = target::X86Isa::from_flags(&args.mflags);
        target.x86 = resolve_x86_options(args, &target)?;
    } else {
        let (bp, bp_warnings) = resolve_branch_protection(&args.mflags, &target)
            .map_err(|msg| vec![format!("{}: {}", gettext("error"), msg)])?;
        target.branch_protection = bp;
        warnings.extend(bp_warnings);
        target.aarch64_isa = target::Aarch64Isa::from_flags(target.os, &args.mflags);
    }

    let code = f_options::CodeOptions::from_names(&args.fopts, &target)?;
    target.short_wchar = code.short_wchar;
    builtins::configure(
        code.freestanding,
        args.fno_builtin,
        &args.fno_builtin_funcs,
        args.fgnu89_inline,
    );
    if let Some(signedness) = args.plain_char {
        target.plain_char = signedness;
    }

    Ok(ResolvedTarget {
        target,
        code,
        warnings,
    })
}
