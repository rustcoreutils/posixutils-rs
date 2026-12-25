//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Post-inlining and post-optimization semantic diagnostics:
// - `__builtin_va_arg_pack` / `__builtin_va_arg_pack_len` forwarding checks
// - `always_inline` recursion and unresolved-call diagnostics
// - Reserved frame pointer check
// - `__attribute__((error(...)))` / `__attribute__((warning(...)))` surviving
//   call diagnostics
//

use gettextrs::gettext;
use std::collections::{BTreeMap, HashSet};

use crate::diag::Position;
use crate::ir::inline;
use crate::ir::{Function, Module, Opcode};
use crate::opt::{Convergence, OptReport, Optimization};

/// Where a forwarding function names its caller's variadic arguments: the
/// first `__builtin_va_arg_pack()` or `__builtin_va_arg_pack_len()` in its
/// body, by spelling and position.
#[derive(Debug, Clone, Copy, PartialEq)]
struct PackUse {
    builtin: &'static str,
    pos: Position,
}

/// Static forwarding functions recorded before optimization so surviving
/// address-taken uses can be diagnosed after dead code has been eliminated.
pub struct Forwarders(BTreeMap<String, PackUse>);

/// The first pack builtin `func` uses, or `None` for a function that forwards
/// nothing.
fn pack_use(func: &Function) -> Option<PackUse> {
    func.blocks.iter().flat_map(|b| &b.insns).find_map(|i| {
        Some(PackUse {
            builtin: i.va_arg_pack_builtin()?,
            pos: i.pos.unwrap_or_default(),
        })
    })
}

/// Whether `func` names its caller's variadic arguments -- that is, whether
/// its body contains `__builtin_va_arg_pack()` or `__builtin_va_arg_pack_len()`.
fn forwards_caller_arguments(func: &Function) -> bool {
    pack_use(func).is_some()
}

/// What would need an out-of-line copy of a forwarding function.
#[derive(Debug, Clone, Copy, PartialEq)]
enum CopyDemand {
    /// The function is an external definition, which must be emitted.
    ExternalDefinition,
    /// Its address survives optimization, so something may call it there.
    AddressTaken,
}

/// A forwarding function something needs as an object of its own, which it
/// cannot be: what it forwards exists only at a call site it is inlined into.
#[derive(Debug, PartialEq)]
struct ForwarderCopy {
    function: String,
    pack: PackUse,
    /// Where the copy is asked for: the address-taking instruction, or the
    /// pack builtin when nothing nearer has a position.
    pos: Position,
    why: CopyDemand,
}

/// The forwarding functions that are external definitions.
///
/// Asked before `suppress_forwarding_bodies` clears `emit`, which until then
/// says whether the function provides its definition: an inline definition
/// (C17 6.7.4p7, or `gnu_inline`) leaves that to another translation unit,
/// and a `static` one needs a copy only if its address is taken.
fn external_forwarders(module: &Module) -> Vec<ForwarderCopy> {
    module
        .functions
        .iter()
        .filter(|f| f.emit && !f.is_static)
        .filter_map(|f| {
            pack_use(f).map(|pack| ForwarderCopy {
                function: f.name.clone(),
                pack,
                pos: pack.pos,
                why: CopyDemand::ExternalDefinition,
            })
        })
        .collect()
}

/// The `static` forwarding functions, whose address would need a copy.
///
/// Recorded before optimization, which may rewrite a forwarder's own body.
fn static_forwarders(module: &Module) -> BTreeMap<String, PackUse> {
    module
        .functions
        .iter()
        .filter(|f| f.emit && f.is_static)
        .filter_map(|f| pack_use(f).map(|pack| (f.name.clone(), pack)))
        .collect()
}

/// The forwarders in `forwarders` whose address is still taken: by an emitted
/// function, or in a global's initializer. One each, at the first place found.
///
/// Asked after optimization, as gcc does: an address that is never used is
/// deleted at `-O1` and above, and then nothing needs the copy.
fn forwarder_addresses(
    module: &Module,
    forwarders: &BTreeMap<String, PackUse>,
) -> Vec<ForwarderCopy> {
    let mut found: BTreeMap<&str, Position> = BTreeMap::new();
    for func in module.functions.iter().filter(|f| f.emit) {
        for insn in func.blocks.iter().flat_map(|b| &b.insns) {
            if insn.op != Opcode::SymAddr {
                continue;
            }
            let Some(name) = insn.src.first().and_then(|&s| func.global_sym_name(s)) else {
                continue;
            };
            if let Some((name, pack)) = forwarders.get_key_value(name) {
                found
                    .entry(name.as_str())
                    .or_insert(insn.pos.unwrap_or(pack.pos));
            }
        }
    }
    // A global's initializer has no position of its own.
    let names: HashSet<String> = forwarders.keys().cloned().collect();
    let mut in_initializers = HashSet::new();
    for global in &module.globals {
        inline::collect_func_refs_from_initializer(&global.init, &names, &mut in_initializers);
    }
    for (name, pack) in forwarders {
        if in_initializers.contains(name) {
            found.entry(name.as_str()).or_insert(pack.pos);
        }
    }

    found
        .into_iter()
        .map(|(name, pos)| ForwarderCopy {
            function: name.to_string(),
            pack: forwarders[name],
            pos,
            why: CopyDemand::AddressTaken,
        })
        .collect()
}

/// Report each forwarder that would need a copy. GCC rejects the same
/// programs: "invalid use of '__builtin_va_arg_pack ()'".
fn report_forwarder_copies(copies: &[ForwarderCopy]) {
    for copy in copies {
        let template = match copy.why {
            CopyDemand::ExternalDefinition => {
                "invalid use of '{0} ()': '{1}' forwards its caller's arguments, so it cannot be an external definition"
            }
            CopyDemand::AddressTaken => {
                "invalid use of '{0} ()': '{1}' forwards its caller's arguments, so its address cannot be taken"
            }
        };
        crate::diag::error_args(copy.pos, template, &[copy.pack.builtin, &copy.function]);
    }
}

/// Keep a forwarding function's body out of the object file.
///
/// The parser has already required it to be `always_inline`, so every call is
/// substituted; the standalone copy would have nothing to forward.
fn suppress_forwarding_bodies(module: &mut Module) {
    for func in &mut module.functions {
        if forwards_caller_arguments(func) {
            func.emit = false;
        }
    }
}

/// Diagnose external forwarders, snapshot static forwarders, and suppress
/// standalone bodies of forwarding functions ahead of inlining.
pub fn prepare_forwarders(module: &mut Module) -> Forwarders {
    report_forwarder_copies(&external_forwarders(module));
    let forwarders = static_forwarders(module);
    suppress_forwarding_bodies(module);
    Forwarders(forwarders)
}

/// Diagnose a call the inliner had to splice and could not.
///
/// Two kinds of function must never be left as a call. A
/// `__builtin_va_arg_pack` forwarder is suppressed on the assumption it always
/// inlines. And an `always_inline` function is, to gcc, always inlined: one
/// whose body can never be copied -- it builds its own variadic frame,
/// contains a computed goto, saves a label in a static, receives a non-local
/// goto -- is rejected wherever it is called, out-of-line copy or not, in
/// gcc's words. One that is merely recursive, returns an address or is also
/// `noinline` is an error only when no out-of-line copy exists to call; gcc
/// at -O2 leaves a self-recursive one's inner call standing too.
///
/// Nothing about a *caller* -- its size, its recursion -- refuses an
/// `always_inline` splice (`ir::inline::should_inline`), so no such call
/// survives for a reason this does not know.
///
/// A plain C99 inline definition is deliberately not in this set: its
/// external definition may live in another translation unit, so an ordinary
/// call to it is correct and the linker resolves it.
fn check_forwarding_resolved(module: &Module, already: &HashSet<&str>) {
    enum Unresolved {
        Forwarder,
        NeverCopied(&'static str),
        NoOutOfLineCopy,
    }
    let impossible = crate::ir::inline::impossible_always_inline(module);
    let unresolved: BTreeMap<&str, Unresolved> = module
        .functions
        .iter()
        .filter_map(|f| {
            let why = if !f.emit && forwards_caller_arguments(f) {
                Unresolved::Forwarder
            } else {
                match impossible.get(&f.name) {
                    Some(Some(reason)) => Unresolved::NeverCopied(reason),
                    Some(None) if !f.emit => Unresolved::NoOutOfLineCopy,
                    _ => return None,
                }
            };
            Some((f.name.as_str(), why))
        })
        .collect();
    if unresolved.is_empty() {
        return;
    }

    // One report per unresolved callee, however many times it is called.
    let mut reported = std::collections::BTreeSet::new();
    for func in module.functions.iter().filter(|f| f.emit) {
        for insn in func.blocks.iter().flat_map(|b| &b.insns) {
            // A `__builtin_X` call reaches the library's `X`, which has the
            // out-of-line definition this one lacks.
            let Some(callee) = insn.local_callee() else {
                continue;
            };
            let Some(why) = unresolved.get(callee) else {
                continue;
            };
            if !already.contains(callee) && reported.insert(callee) {
                // The call site, not line 0: it is the thing that cannot be
                // resolved, and the only position either function still has.
                let pos = insn.pos.unwrap_or_default();
                let text = match why {
                    Unresolved::Forwarder => "'__builtin_va_arg_pack' in '{0}' could not be forwarded: the function was not inlined",
                    Unresolved::NeverCopied(reason) => reason,
                    Unresolved::NoOutOfLineCopy => "inlining failed in call to 'always_inline' '{0}', which has no out-of-line definition",
                };
                crate::diag::error_args(pos, text, &[callee]);
            }
        }
    }
}

/// A file-scope register variable in the frame pointer, which every c17
/// function sets up for its own frame. gcc refuses a function that needs
/// one, once per unit, at the first; to c17 every function does. A unit
/// that defines none compiles.
fn check_reserved_frame_pointer(module: &Module) {
    if !module.global_registers.iter().any(|r| r.is_frame_pointer()) {
        return;
    }
    if let Some(func) = module.functions.iter().find(|f| f.emit) {
        crate::diag::error(
            crate::arch::func_pos(func),
            &gettext("frame pointer required, but reserved"),
        );
    }
}

/// gcc's verdict on recursion among `always_inline` functions, which it can
/// never finish splicing; answers the functions it named.
///
/// A cycle through two or more ([`inline::always_inline_cycles`]) is
/// rejected at every level once anything keeps it, naming the first one
/// defined, at its call from inside the cycle. A function that calls itself
/// is rejected at -O0 when another function calls it -- gcc splices that
/// call and leaves the recursive ones inside the copy -- and at -O1 and -Og
/// whenever it is kept. From -O2 gcc's verdict turns on whether its
/// tail-recursion pass removed the call first; c17 has no such pass to match
/// and accepts, calling the out-of-line copy as it does at every level.
///
/// Reported at each recursive call site, the `called from here` of gcc's
/// note: the position c17 has for a call.
fn check_always_inline_recursion(module: &Module, opt: Optimization) -> HashSet<&str> {
    let calls_to = |caller: &'_ Function, callee: &str| -> Vec<Position> {
        let mut sites: Vec<_> = caller
            .blocks
            .iter()
            .flat_map(|b| &b.insns)
            .filter(|insn| insn.local_callee() == Some(callee))
            .map(|insn| insn.pos.unwrap_or_default())
            .collect();
        sites.dedup();
        sites
    };
    let mut named = HashSet::new();
    for cycle in inline::always_inline_cycles(module) {
        let first = &module.functions[cycle[0]];
        let (template, sites) = if cycle.len() > 1 {
            if !cycle.iter().any(|&i| module.functions[i].emit) {
                continue;
            }
            let site = cycle[1..]
                .iter()
                .flat_map(|&i| calls_to(&module.functions[i], &first.name))
                .take(1)
                .collect();
            (
                "inlining failed in call to 'always_inline' '{0}': function not inlinable",
                site,
            )
        } else if !opt.optimizes() {
            let called_elsewhere = module
                .functions
                .iter()
                .filter(|f| f.emit && f.name != first.name)
                .any(|f| !calls_to(f, &first.name).is_empty());
            if !called_elsewhere {
                continue;
            }
            (
                "inlining failed in call to 'always_inline' '{0}': function not considered for inlining",
                calls_to(first, &first.name),
            )
        } else if !opt.inlines_aggressively() && first.emit {
            (
                "inlining failed in call to 'always_inline' '{0}': recursive inlining",
                calls_to(first, &first.name),
            )
        } else {
            continue;
        };
        for pos in sites {
            crate::diag::error_args(pos, template, &[&first.name]);
        }
        named.insert(first.name.as_str());
    }
    named
}

/// Run the semantic checks required immediately after inlining finishes.
pub fn check_post_inline(module: &Module, opt: Optimization) {
    check_reserved_frame_pointer(module);
    let recursive = check_always_inline_recursion(module, opt);
    check_forwarding_resolved(module, &recursive);
}

/// gcc's diagnostic for every call that survived optimization to a
/// function declared with `error("msg")` or `warning("msg")`, at the call,
/// the error first.
///
/// After the optimizer, as gcc reports them while expanding the calls that
/// are left: a call in a branch the optimizer proved dead is no call, which
/// is what the Linux kernel's `BUILD_BUG_ON` relies on, and a call inlined
/// into another function is reported once, where it was written. A call
/// through a pointer the optimizer made direct is a direct call by then.
///
/// If a function did not reach a fixed point, we fail closed with a
/// convergence diagnostic instead of presenting a potentially unpruned
/// attribute call as if optimization had finished.
pub fn report_attribute_calls(module: &Module, report: &OptReport) {
    use crate::parse::ast::CallDiagnostics;
    let defined = module
        .functions
        .iter()
        .map(|f| (f.name.as_str(), &f.symbol_attrs.call_diagnostics));
    let declared = module
        .declared_symbol_attrs
        .iter()
        .map(|(name, attrs)| (name.as_str(), &attrs.call_diagnostics));
    let said: std::collections::HashMap<&str, &CallDiagnostics> = defined
        .chain(declared)
        .filter(|(_, d)| d.error.is_some() || d.warning.is_some())
        .collect();
    if said.is_empty() {
        return;
    }
    let unconverged: std::collections::HashMap<&str, &Convergence> = report
        .unconverged
        .iter()
        .map(|c| (c.function.as_str(), c))
        .collect();
    for func in module.functions.iter().filter(|f| f.emit) {
        let mut reported_unconverged = false;
        for insn in func.blocks.iter().flat_map(|b| &b.insns) {
            if insn.op != Opcode::Call {
                continue;
            }
            let Some(callee) = insn.extra().func_name.as_deref() else {
                continue;
            };
            let Some(diags) = said.get(callee) else {
                continue;
            };
            let pos = insn.pos.unwrap_or_default();
            if let Some(conv) = unconverged.get(func.name.as_str()) {
                if !reported_unconverged {
                    let iters = conv.iterations.to_string();
                    crate::diag::error_args(
                        pos,
                        "optimization of '{0}' did not converge after {1} iterations; cannot verify call-attribute diagnostics",
                        &[&func.name, &iters],
                    );
                    reported_unconverged = true;
                }
                continue;
            }
            // The C name, as gcc says it, not an asm label's.
            let named = diags.name.as_deref().unwrap_or(callee);
            if let Some(msg) = &diags.error {
                crate::diag::error_args(
                    pos,
                    "call to '{0}' declared with attribute error: {1}",
                    &[named, msg],
                );
            }
            if let Some(msg) = &diags.warning {
                crate::diag::group_warning_args(
                    "attribute-warning",
                    pos,
                    "call to '{0}' declared with attribute warning: {1}",
                    &[named, msg],
                );
            }
        }
    }
}

/// Run the semantic checks required after all optimization passes complete.
pub fn check_post_opt(module: &Module, forwarders: &Forwarders, report: &OptReport) {
    report_forwarder_copies(&forwarder_addresses(module, &forwarders.0));
    report_attribute_calls(module, report);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Instruction, Pseudo, PseudoId};
    use crate::target::Target;
    use crate::types::TypeTable;
    use crate::units::Bits;

    fn at_line(line: u32) -> Position {
        Position {
            line,
            ..Default::default()
        }
    }

    fn function_of(name: &str, types: &TypeTable, insns: Vec<Instruction>) -> Function {
        let mut func = Function::new(name, types.int_id);
        let mut b = BasicBlock::new(BasicBlockId(0));
        b.add_insn(Instruction::new(Opcode::Entry));
        for insn in insns {
            b.add_insn(insn);
        }
        b.add_insn(Instruction::ret(None));
        func.add_block(b);
        func.entry = BasicBlockId(0);
        func
    }

    fn module_with_forwarder(types: &TypeTable, body: Vec<Instruction>) -> Module {
        let mut count = function_of(
            "count",
            types,
            vec![Instruction::new(Opcode::VaArgPackLen)
                .with_target(PseudoId(1))
                .with_pos(at_line(2))],
        );
        count.is_static = true;
        let mut main = function_of("main", types, body);
        main.add_pseudo(Pseudo::sym(PseudoId(1), "count".to_string()));
        main.next_pseudo = 3;
        let mut module = Module::default();
        module.functions.extend([count, main]);
        module
    }

    /// A taken address is found where it is taken, a call is not an address,
    /// and an address in an initializer falls back to the builtin's position.
    #[test]
    fn forwarder_addresses_are_found_where_taken() {
        let target = Target::host();
        let types = TypeTable::new(&target);
        let pack = PackUse {
            builtin: "__builtin_va_arg_pack_len",
            pos: at_line(2),
        };

        let mut taken = module_with_forwarder(
            &types,
            vec![
                Instruction::sym_addr(PseudoId(2), PseudoId(1), types.int_id).with_pos(at_line(5)),
            ],
        );
        let forwarders = static_forwarders(&taken);
        assert_eq!(forwarders.get("count"), Some(&pack));
        assert_eq!(
            forwarder_addresses(&taken, &forwarders),
            vec![ForwarderCopy {
                function: "count".to_string(),
                pack,
                pos: at_line(5),
                why: CopyDemand::AddressTaken,
            }]
        );

        let called = module_with_forwarder(
            &types,
            vec![Instruction::call(
                None,
                "count",
                vec![],
                vec![],
                types.int_id,
                Bits::new(32),
            )],
        );
        assert!(forwarder_addresses(&called, &static_forwarders(&called)).is_empty());

        let mut tabled = module_with_forwarder(&types, vec![]);
        tabled.globals.push(crate::ir::GlobalDef::new(
            "tbl",
            types.int_id,
            crate::ir::Initializer::SymAddr("count".to_string()),
        ));
        let copies = forwarder_addresses(&tabled, &static_forwarders(&tabled));
        assert_eq!(copies.len(), 1);
        assert_eq!(copies[0].pos, at_line(2));

        // Taken only inside a function that is not emitted: nothing calls it.
        taken.functions[1].emit = false;
        assert!(forwarder_addresses(&taken, &forwarders).is_empty());

        // `int use(int count) { sink(&count); }`: the address of a parameter
        // spelled like the forwarder, which is not the forwarder.
        let mut shadowed = module_with_forwarder(
            &types,
            vec![Instruction::sym_addr(
                PseudoId(2),
                PseudoId(1),
                types.int_id,
            )],
        );
        shadowed.functions[1].add_local("count", PseudoId(1), types.int_id, None, None);
        assert!(forwarder_addresses(&shadowed, &static_forwarders(&shadowed)).is_empty());
    }

    /// Only an emitted, non-`static` forwarder is an external definition; an
    /// inline definition leaves that to another translation unit.
    #[test]
    fn external_forwarders_are_the_emitted_external_ones() {
        let target = Target::host();
        let types = TypeTable::new(&target);
        let mut module = module_with_forwarder(&types, vec![]);
        assert!(external_forwarders(&module).is_empty(), "static");

        module.functions[0].is_static = false;
        let copies = external_forwarders(&module);
        assert_eq!(copies.len(), 1);
        assert_eq!(copies[0].why, CopyDemand::ExternalDefinition);
        assert_eq!(copies[0].pos, at_line(2));
        assert!(static_forwarders(&module).is_empty());

        module.functions[0].emit = false;
        assert!(external_forwarders(&module).is_empty(), "inline definition");
    }
}
