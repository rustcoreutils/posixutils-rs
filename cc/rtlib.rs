//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Runtime library function names for soft-float and complex operations.
//
// This module holds the `_Float16` conversion helpers, and only those.
//
// It is not the single source of truth for runtime-helper names: the
// load-bearing ones are written at their call sites --
// __divti3/__udivti3/__modti3/__umodti3 in arch/mapping.rs, the whole __*tf*
// IEEE-quad family in arch/aarch64/mapping.rs, and bare memcpy/memset in
// arch/x86_64/features.rs. All are stable libgcc and compiler-rt export names,
// so this file cannot be read as a complete inventory.
//
// Both libgcc and compiler-rt provide the same names for these operations, so
// the rtlib choice only affects which library gets linked, not the generated
// code.
//
// Naming convention for floating-point suffixes:
// - sf = single float (32-bit)
// - df = double float (64-bit)
// - xf = x87 80-bit extended format (x86-64)
// - tf = 128-bit IEEE quad format (AArch64/Linux)
//
// For complex operations:
// - sc3 = single complex (float _Complex)
// - dc3 = double complex (double _Complex)
// - xc3 = x87 extended complex (long double _Complex on x86-64)
// - tc3 = quad complex (long double _Complex on AArch64/Linux)
//

use crate::target::{Arch, Os, Target};

/// ABI used for Float16 parameters/returns in rtlib functions.
///
/// Different runtime libraries use different ABIs for passing Float16 values:
/// - compiler-rt (used by clang): Float16 passed as 16-bit integer in GP registers
/// - libgcc (used by GCC): Float16 passed in XMM registers (SSE ABI)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Float16Abi {
    /// Float16 passed/returned as 16-bit integer in GP registers (RDI/RAX on x86-64)
    /// Used by compiler-rt (LLVM/clang runtime library)
    Integer,
    /// Float16 passed/returned in XMM registers using SSE ABI
    /// Used by libgcc (GCC runtime library)
    Sse,
}

/// Runtime library function name provider.
///
/// Provides function names and ABI information for soft-float and complex
/// arithmetic operations. The rtlib determines calling conventions for
/// operations that require runtime library support.
///
/// Currently, the rtlib is inferred from the target:
/// - macOS: compiler-rt (LLVM runtime)
/// - Linux: libgcc (GCC runtime)
///
/// Future: explicit rtlib selection could be added via command-line flag.
pub struct RtlibNames<'a> {
    target: &'a Target,
}

impl<'a> RtlibNames<'a> {
    /// Create a new RtlibNames for the given target
    pub fn new(target: &'a Target) -> Self {
        Self { target }
    }

    /// Returns the ABI used by this rtlib for Float16 parameters/returns.
    ///
    /// This is an rtlib attribute - different runtime libraries have different
    /// calling conventions for Float16:
    /// - compiler-rt: INTEGER ABI (Float16 as 16-bit int in GP registers)
    /// - libgcc: SSE ABI (Float16 in XMM registers)
    ///
    /// Currently inferred from target OS (macOS → compiler-rt, Linux → libgcc).
    pub fn float16_abi(&self) -> Float16Abi {
        if self.target.arch != Arch::X86_64 {
            // AArch64 uses native FP16 instructions, not rtlib
            return Float16Abi::Sse;
        }
        match self.target.os {
            Os::MacOS => Float16Abi::Integer, // compiler-rt
            Os::Linux => Float16Abi::Sse,     // libgcc
            Os::FreeBSD => Float16Abi::Sse,   // libgcc
        }
    }

    // Float16 (_Float16) operations

    /// Get function name for a floating-point conversion involving binary16.
    pub fn float16_convert(
        &self,
        from: crate::float::FpFormat,
        to: crate::float::FpFormat,
    ) -> Option<&'static str> {
        use crate::float::FpFormat::*;
        match (from, to) {
            (Binary16, Binary32) => Some("__extendhfsf2"),
            (Binary32, Binary16) => Some("__truncsfhf2"),
            (Binary16, Binary64) => Some("__extendhfdf2"),
            (Binary64, Binary16) => Some("__truncdfhf2"),
            (Binary16, X87Extended) => Some("__extendhfxf2"),
            (X87Extended, Binary16) => Some("__truncxfhf2"),
            (Binary16, Binary128) => Some("__extendhftf2"),
            (Binary128, Binary16) => Some("__trunctfhf2"),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::float::FpFormat::*;

    // Float16 (_Float16) rtlib tests

    #[test]
    fn test_float16_convert() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let rtlib = RtlibNames::new(&target);

        assert_eq!(
            rtlib.float16_convert(Binary16, Binary32),
            Some("__extendhfsf2")
        );
        assert_eq!(
            rtlib.float16_convert(Binary32, Binary16),
            Some("__truncsfhf2")
        );
        assert_eq!(
            rtlib.float16_convert(Binary16, Binary64),
            Some("__extendhfdf2")
        );
        assert_eq!(
            rtlib.float16_convert(Binary64, Binary16),
            Some("__truncdfhf2")
        );
        assert_eq!(
            rtlib.float16_convert(Binary16, X87Extended),
            Some("__extendhfxf2")
        );
        assert_eq!(
            rtlib.float16_convert(X87Extended, Binary16),
            Some("__truncxfhf2")
        );
        assert_eq!(
            rtlib.float16_convert(Binary16, Binary128),
            Some("__extendhftf2")
        );
        assert_eq!(
            rtlib.float16_convert(Binary128, Binary16),
            Some("__trunctfhf2")
        );
        assert_eq!(rtlib.float16_convert(Binary32, Binary64), None);
    }

    // ========================================================================
}
