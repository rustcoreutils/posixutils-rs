//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Inlines small functions at their call sites, and drops static functions
// left with none. Performed at the IR level so that the later passes
// (InstCombine, DCE) see the inlined code.
//

use super::memexpand;
use super::{
    BasicBlock, BasicBlockId, Function, Instruction, Module, Opcode, Pseudo, PseudoId, PseudoKind,
};
use crate::opt::Optimization;
use crate::types::{TypeId, TypeTable};
use crate::units::{Bits, ByteSize};
use std::collections::{HashMap, HashSet};

// Inlining Constants

/// Iterations of the inlining pass that consider every call site (handles
/// nested inlining). Past these, only `always_inline` call sites are
/// spliced, for as many more iterations as a chain of them takes.
const MAX_INLINE_ITERATIONS: usize = 3;

/// Functions with this many instructions or fewer are always inlined
/// (subject to growth limits — see LARGE_FUNCTION_GROWTH).
const ALWAYS_INLINE_SIZE: usize = 10;

/// Functions with inline hint and this many instructions or fewer are inlined
const HINT_INLINE_SIZE: usize = 50;

/// Maximum function size to inline at -O2 or higher (single call site)
const MAX_INLINE_SIZE: usize = 100;

/// Functions with at least this many instructions are considered "large."
/// Growth limits are enforced once a caller reaches this size.
/// GCC uses 2700; we use a lower value because c17's stack frames grow
/// ~8 bytes per inlined instruction (no register promotion for addr-taken
/// locals), so frame bloat becomes significant earlier than in GCC.
const LARGE_FUNCTION_INSNS: usize = 500;

/// Maximum growth (%) allowed for large functions via inlining.
/// A function of size N can grow to N * (1 + LARGE_FUNCTION_GROWTH/100).
/// GCC default: 100 (2x). We use 50%.
const LARGE_FUNCTION_GROWTH: usize = 50;

/// Hard cap on caller size beyond which ALL inlining is disabled.
/// This is a c17-specific workaround: without register promotion for
/// addr-taken locals, c17's stack frames grow linearly with inlined code.
/// GCC/LLVM don't need this because they keep addr-taken locals in registers.
/// Functions this large (e.g., _PyEval_EvalFrameDefault at ~400K instructions)
/// gain little from inlining but suffer severe frame bloat.
/// TODO: remove this once register promotion is implemented.
const HARD_CALLER_SIZE_CAP: usize = 5000;

/// Maximum estimated stack frame (bytes) for recursive callers.
/// Beyond this, no inlining into the caller is allowed.
/// LLVM uses 1024 bytes. We match that value.
const RECURSIVE_CALLER_MAX_STACK: usize = 1024;

const DEFAULT_REMAP_CAPACITY: usize = 64;
const DEFAULT_ORDER_CAPACITY: usize = 16;

// Inline Candidate Analysis

/// A caller's size, as [`function_size`] measures it, for one decision.
#[derive(Debug, Clone, Copy)]
struct CallerSize {
    /// Including every call site already accepted for splicing.
    now: usize,
    /// Before this pass inlined anything into it: what the growth limit is
    /// proportional to.
    original: usize,
}

impl CallerSize {
    #[cfg(test)]
    fn unchanged(size: usize) -> CallerSize {
        CallerSize {
            now: size,
            original: size,
        }
    }
}

/// What an instruction costs in the size every inlining decision is made on:
/// 0 for one that emits no code of its own once the function is simplified,
/// 1 for anything else.
///
/// The free ones are bookkeeping -- `Nop`, `Entry`, a phi and its sources --
/// and the `Copy`s and `SetVal`s promotion and linearization leave by the
/// dozen: a constant becomes an immediate and a copy is propagated away. They
/// are close to half of a raw count, which is what every threshold below was
/// being compared against, and `Nop`s only grow as passes kill instructions.
fn insn_cost(insn: &Instruction) -> usize {
    match insn.op {
        Opcode::Nop
        | Opcode::Entry
        | Opcode::Phi
        | Opcode::PhiSource
        | Opcode::Copy
        | Opcode::SetVal
        | Opcode::LifetimeEnd => 0,
        _ => 1,
    }
}

/// The size of `func` as the inliner measures it; see [`insn_cost`]. One
/// rule for a callee and a caller alike.
fn function_size(func: &Function) -> usize {
    func.blocks
        .iter()
        .flat_map(|b| &b.insns)
        .map(insn_cost)
        .sum()
}

/// Metadata about a function's suitability for inlining
#[derive(Debug, Clone, Default)]
pub struct InlineCandidate {
    /// Estimated instruction count (for heuristics)
    pub estimated_size: usize,
    /// Whether function is marked with `inline` keyword
    pub has_inline_hint: bool,
    /// Whether function is marked `__attribute__((noinline))`
    pub is_noinline: bool,
    /// Whether function is marked `__attribute__((always_inline))`
    pub is_always_inline: bool,
    /// Whether function is recursive (calls itself)
    pub is_recursive: bool,
    /// Whether function uses va_args (should not inline)
    /// The callee builds its own variadic frame (`va_start`), which reads the
    /// enclosing function's register save area and named-parameter counts.
    /// Neither survives a splice into a different function, so this is a hard
    /// disqualifier.
    pub defines_varargs_frame: bool,
    /// The callee only *reads* a `va_list` it was handed (`va_arg`, `va_end`,
    /// `va_copy`). That is a read-modify-write through a pointer -- `va_list`
    /// decays to one at the call site -- so it splices correctly, and the
    /// caller's `ap` advances exactly as the C99 semantics require.
    ///
    /// Kept separate from the flag above because lumping the two together
    /// refused an `always_inline` C99 inline definition that merely consumes a
    /// `va_list`: never inlined, never emitted, and the call left dangling at
    /// link.
    pub consumes_va_list: bool,
    /// Whether another object may replace this definition, at link time or
    /// at load time: [`Function::is_interposable`].
    ///
    /// Its body is therefore not authoritative: what runs may be some other
    /// definition entirely, so splicing this one in is a miscompile whenever
    /// the two differ. gcc never inlines one.
    pub is_interposable: bool,
    /// Whether the function contains a computed `goto *p`.
    ///
    /// Taking a label's address is not enough to refuse: each copy gets its
    /// own blocks and its own label symbols, which is also what gcc does --
    /// the addresses differ between copies. But a computed goto may jump to
    /// an address saved by an *earlier* call, which in another copy names a
    /// block of a different function altogether. gcc never inlines one
    /// ("contains a computed goto"), and neither does c17.
    pub has_computed_goto: bool,
    /// Whether a label address initializes a static object -- see
    /// `Function::saves_label_in_static`. That table names the blocks of the
    /// out-of-line body, so no copy of the body can use it.
    pub saves_label_in_static: bool,
    /// Whether the function contains a `__builtin_setjmp` -- see
    /// `Function::receives_nonlocal_goto`. gcc never copies one ("can never
    /// be copied because it receives a non-local goto"), and neither does
    /// c17: the resume point belongs to the function's own frame.
    pub receives_nonlocal_goto: bool,
    /// Whether the function calls one that returns twice -- see
    /// `Function::calls_returns_twice`. gcc never inlines one ("can never be
    /// inlined because it uses setjmp"), and neither does c17.
    pub calls_returns_twice: bool,
    /// Whether the function forwards its caller's variadic arguments with
    /// `__builtin_va_arg_pack()` or `__builtin_va_arg_pack_len()`. Such a
    /// function has no out-of-line form -- what it forwards exists only at a
    /// call site -- so every call must be spliced, whatever c17's own caps say.
    pub forwards_caller_arguments: bool,
    /// Number of times this function is called in the module
    pub call_count: usize,
    /// Number of declared parameters (used to estimate call-site overhead)
    pub param_count: usize,
    /// Whether splicing this body introduces stack frame space (unpromoted
    /// locals or `alloca`)
    pub adds_frame_space: bool,
    /// The x86-64 ISA the body was compiled for; see [`isa_allows_inlining`].
    pub isa: crate::target::X86Isa,
}

/// Whether a body compiled for `callee` may be spliced into a function
/// compiled for `caller`: only when the caller has every extension the
/// callee's code may use, gcc's rule for `target` functions. A
/// `target("sse4.1")` body inlined into a baseline function would run SSE4.1
/// instructions wherever the baseline one runs -- the very thing the runtime
/// dispatch around it exists to prevent. The other way is safe: baseline
/// code is valid in an SSE4.1 function, and gcc inlines it.
fn isa_allows_inlining(caller: crate::target::X86Isa, callee: crate::target::X86Isa) -> bool {
    caller.includes(callee)
}

impl InlineCandidate {
    /// Why no copy of this function's body can ever be made, in gcc's words
    /// (`{0}` is the function): a property of the body that no call site
    /// changes. gcc rejects an `always_inline` function that has one, at
    /// every level, wherever it is called.
    fn never_copied(&self) -> Option<&'static str> {
        if self.defines_varargs_frame {
            Some("function '{0}' can never be inlined because it uses variable argument lists")
        } else if self.saves_label_in_static {
            // Before the computed goto that usually reads the table, as gcc
            // checks them.
            Some("function '{0}' can never be copied because it saves address of local label in a static variable")
        } else if self.has_computed_goto {
            Some("function '{0}' can never be inlined because it contains a computed goto")
        } else if self.receives_nonlocal_goto {
            Some("function '{0}' can never be copied because it receives a non-local goto")
        } else if self.calls_returns_twice {
            Some("function '{0}' can never be inlined because it uses setjmp")
        } else {
            None
        }
    }

    /// Whether no call site can ever substitute this function's body.
    ///
    /// Every one of these is a property of the *callee* -- the body cannot
    /// be spliced at all, or (recursion, `noinline`) is not -- so
    /// `__attribute__((always_inline))` on such a function is a contradiction,
    /// which `opt::check_forwarding_resolved` reports as gcc does. Nothing
    /// about the *caller* -- its size, its recursion -- ever refuses an
    /// `always_inline` callee: see [`should_inline`].
    fn cannot_be_inlined(&self) -> bool {
        self.never_copied().is_some() || self.is_recursive || self.is_noinline
    }

    /// Approximate cost of the call sequence this callee replaces: the call
    /// itself, argument setup, and the callee's own return (`Ret` is counted
    /// in `estimated_size` but eliminated when spliced).
    fn call_cost(&self) -> usize {
        2 + self.param_count
    }

    /// Net instruction growth from splicing this callee at one call site.
    fn net_growth(&self) -> usize {
        self.estimated_size.saturating_sub(self.call_cost())
    }

    /// Whether splicing this callee adds no stack frame space and no
    /// appreciable code size over the call it replaces (e.g. a field accessor
    /// or single-statement mutator). Such callees are exempt from caller-size
    /// and recursive-caller caps.
    fn never_grows(&self) -> bool {
        !self.adds_frame_space && self.estimated_size <= 3 + self.param_count
    }
}

/// The `always_inline` functions no call site can ever substitute, each with
/// gcc's reason when its body can never be copied at all
/// ([`InlineCandidate::never_copied`]).
///
/// What `opt::check_forwarding_resolved` reports. Asked of the same analysis
/// the inliner itself uses, so the two cannot drift apart.
pub(crate) fn impossible_always_inline(
    module: &Module,
) -> std::collections::BTreeMap<String, Option<&'static str>> {
    analyze_all_functions(module)
        .into_iter()
        .filter(|(_, c)| c.is_always_inline && !c.is_noinline && c.cannot_be_inlined())
        .map(|(name, c)| (name, c.never_copied()))
        .collect()
}

/// The cycles of calls among `always_inline` functions: `a` calls `b` calls
/// `a`, or `f` calls itself. Each splice of one brings in a call to the
/// next, so forcing them would never end; they are recursive. A cycle
/// through any other function ends by itself, since only `always_inline`
/// calls are spliced without limit.
///
/// Each cycle is its members' indices in `module.functions`, in definition
/// order; a single member is a function that calls itself. Tarjan's
/// strongly connected components over that call graph.
pub(crate) fn always_inline_cycles(module: &Module) -> Vec<Vec<usize>> {
    call_cycles(module, |f| f.is_always_inline && !f.is_noinline)
}

/// Whether `func` forwards its caller's variadic arguments via
/// `__builtin_va_arg_pack()` or `__builtin_va_arg_pack_len()`.
fn forwards_caller_arguments(func: &Function) -> bool {
    func.blocks
        .iter()
        .flat_map(|b| &b.insns)
        .any(|insn| insn.va_arg_pack_builtin().is_some())
}

/// Call cycles among all forced-inline functions (`always_inline` and
/// `__builtin_va_arg_pack*` forwarders). Both stay eligible during
/// `forced_only` iterations, so any cycle among them must be marked recursive
/// to guarantee termination.
fn forced_inline_cycles(module: &Module) -> Vec<Vec<usize>> {
    call_cycles(module, |f| {
        (f.is_always_inline || forwards_caller_arguments(f)) && !f.is_noinline
    })
}

/// Build deduplicated directed call-graph adjacency lists over the selected
/// `members` (indices into `module.functions`).
fn build_call_edges(module: &Module, members: &[usize]) -> Vec<Vec<usize>> {
    let idx_of: HashMap<&str, usize> = members
        .iter()
        .enumerate()
        .map(|(v, &i)| (module.functions[i].name.as_str(), v))
        .collect();
    members
        .iter()
        .map(|&i| {
            let mut out: Vec<usize> = module.functions[i]
                .blocks
                .iter()
                .flat_map(|b| &b.insns)
                .filter_map(|insn| insn.local_callee())
                .filter_map(|callee| idx_of.get(callee).copied())
                .collect();
            out.sort_unstable();
            out.dedup();
            out
        })
        .collect()
}

/// Iterative Tarjan's strongly connected components algorithm.
///
/// Returns SCCs in reverse topological order (sinks/callees before sources/
/// callers) without recursing on the host stack, so arbitrarily deep call
/// chains cannot overflow the stack.
fn tarjan_sccs(n: usize, edges: &[Vec<usize>]) -> Vec<Vec<usize>> {
    let mut index: Vec<Option<usize>> = vec![None; n];
    let mut low: Vec<usize> = vec![0; n];
    let mut on_stack: Vec<bool> = vec![false; n];
    let mut tarjan_stack: Vec<usize> = Vec::new();
    let mut call_stack: Vec<(usize, usize)> = Vec::new();
    let mut next: usize = 0;
    let mut sccs: Vec<Vec<usize>> = Vec::new();

    for start in 0..n {
        if index[start].is_some() {
            continue;
        }
        index[start] = Some(next);
        low[start] = next;
        next += 1;
        tarjan_stack.push(start);
        on_stack[start] = true;
        call_stack.push((start, 0));

        while let Some((v, ei)) = call_stack.last_mut() {
            let v = *v;
            if *ei < edges[v].len() {
                let w = edges[v][*ei];
                *ei += 1;
                match index[w] {
                    None => {
                        index[w] = Some(next);
                        low[w] = next;
                        next += 1;
                        tarjan_stack.push(w);
                        on_stack[w] = true;
                        call_stack.push((w, 0));
                    }
                    Some(iw) if on_stack[w] => {
                        low[v] = low[v].min(iw);
                    }
                    Some(_) => {}
                }
            } else {
                call_stack.pop();
                if Some(low[v]) == index[v] {
                    let mut component = Vec::new();
                    while let Some(w) = tarjan_stack.pop() {
                        on_stack[w] = false;
                        component.push(w);
                        if w == v {
                            break;
                        }
                    }
                    sccs.push(component);
                }
                if let Some(&(parent, _)) = call_stack.last() {
                    low[parent] = low[parent].min(low[v]);
                }
            }
        }
    }
    sccs
}

/// The cycles of calls among the functions `member` admits, as
/// [`always_inline_cycles`] gives them.
fn call_cycles(module: &Module, member: impl Fn(&Function) -> bool) -> Vec<Vec<usize>> {
    let members: Vec<usize> = module
        .functions
        .iter()
        .enumerate()
        .filter(|(_, f)| member(f))
        .map(|(i, _)| i)
        .collect();
    let edges = build_call_edges(module, &members);
    let mut cycles: Vec<Vec<usize>> = tarjan_sccs(members.len(), &edges)
        .into_iter()
        // One function alone is a cycle only through itself.
        .filter(|c| c.len() > 1 || edges[c[0]].contains(&c[0]))
        .map(|c| {
            let mut c: Vec<usize> = c.into_iter().map(|v| members[v]).collect();
            c.sort_unstable();
            c
        })
        .collect();
    cycles.sort_unstable();
    cycles
}

/// Compute a bottom-up (callees-before-callers) traversal order over all
/// functions in `module` via Tarjan's strongly connected components.
///
/// Processing callees before their callers and refreshing each callee's
/// `InlineCandidate` immediately after it finishes ensures every caller sees
/// the callee's true post-inline size regardless of source definition order,
/// preventing exponential code blowup on deep call chains.
fn bottom_up_order(module: &Module) -> Vec<usize> {
    let n = module.functions.len();
    let members: Vec<usize> = (0..n).collect();
    let edges = build_call_edges(module, &members);
    let mut order = Vec::with_capacity(n);
    for mut component in tarjan_sccs(n, &edges) {
        component.sort_unstable();
        order.extend(component);
    }
    order
}

/// Build a map of function name -> call count across the entire module in a single pass.
fn build_call_count_map(module: &Module) -> HashMap<String, usize> {
    let mut counts: HashMap<String, usize> = HashMap::with_capacity(module.functions.len());
    for func in &module.functions {
        for bb in &func.blocks {
            for insn in &bb.insns {
                if let Some(callee) = insn.local_callee() {
                    *counts.entry(callee.to_string()).or_insert(0) += 1;
                }
            }
        }
    }
    counts
}

/// Analyze all functions in a module for inlineability
pub fn analyze_all_functions(module: &Module) -> HashMap<String, InlineCandidate> {
    let call_counts = build_call_count_map(module);
    let cyclic: HashSet<usize> = forced_inline_cycles(module).into_iter().flatten().collect();
    let mut candidates = HashMap::with_capacity(module.functions.len());

    for (i, func) in module.functions.iter().enumerate() {
        let mut candidate = analyze_function(func, &call_counts);
        candidate.is_recursive |= cyclic.contains(&i);
        candidate.is_interposable = func.is_interposable(module.exports_interposable);
        candidates.insert(func.name.clone(), candidate);
    }

    candidates
}

/// Analyze a single function for inlineability
fn analyze_function(func: &Function, call_counts: &HashMap<String, usize>) -> InlineCandidate {
    let mut candidate = InlineCandidate {
        saves_label_in_static: func.saves_label_in_static,
        receives_nonlocal_goto: func.receives_nonlocal_goto(),
        calls_returns_twice: func.calls_returns_twice(),
        // `noipa` is `noinline` and more: the more is in `ir::effects`.
        is_noinline: func.is_noinline || func.is_noipa,
        is_always_inline: func.is_always_inline,
        is_interposable: func.is_interposable(false),
        has_inline_hint: func.is_inline,
        param_count: func.params.len(),
        adds_frame_space: !func.locals.is_empty(),
        isa: func.isa,
        ..Default::default()
    };

    candidate.estimated_size = function_size(func);

    // Check for disqualifying patterns
    for bb in &func.blocks {
        for insn in &bb.insns {
            if insn.va_arg_pack_builtin().is_some() {
                candidate.forwards_caller_arguments = true;
            }
            match insn.op {
                Opcode::VaStart => {
                    candidate.defines_varargs_frame = true;
                }
                Opcode::VaArg | Opcode::VaEnd | Opcode::VaCopy => {
                    candidate.consumes_va_list = true;
                }
                Opcode::IndirectBr => {
                    candidate.has_computed_goto = true;
                }
                Opcode::Alloca => {
                    candidate.adds_frame_space = true;
                }
                // A `__builtin_X` call from `X`'s own body reaches the
                // library's `X`, which is not recursion.
                Opcode::Call if insn.local_callee() == Some(func.name.as_str()) => {
                    candidate.is_recursive = true;
                }
                _ => {}
            }
        }
    }

    candidate.call_count = call_counts.get(&func.name).copied().unwrap_or(0);

    candidate
}

// Inlining Decision Heuristics

/// Determine whether to inline a function at a specific call site.
///
/// Uses a hybrid of GCC's growth model and LLVM's recursive-caller stack check:
/// - Callee size thresholds decide if inlining is *desirable*
/// - Proportional growth limit decides if the caller can *afford* it
/// - Recursive callers get an estimated-stack check (LLVM-style)
fn should_inline(
    candidate: &InlineCandidate,
    opt: Optimization,
    caller: CallerSize,
    caller_is_recursive: bool,
) -> bool {
    let caller_size = caller.now;
    // Never inline if disqualifying conditions. These are the ones that make
    // a splice impossible rather than undesirable, and
    // `InlineCandidate::cannot_be_inlined` is where they are listed, so the
    // diagnostic in `opt` and this decision cannot disagree about which is
    // which. It covers `__attribute__((noinline))` -- a directive, not a hint:
    // people reach for it to keep a frame on the stack, to keep a symbol
    // callable, or to work around a miscompile, and size heuristics do not get
    // a vote.
    //
    // `alloca` is not among them: the splice brackets the body with a stack
    // save and restore, so the allocation dies where the call would have
    // returned. Refusing was silent -- gcc inlines these -- and combined with
    // a `__builtin_va_arg_pack` forwarder, whose body is suppressed on the
    // assumption it always inlines, it left an undefined symbol at link.
    if candidate.cannot_be_inlined() {
        return false;
    }

    // A forwarder has no out-of-line form to call instead, so none of the
    // caps below -- all c17's own, none gcc's -- may refuse it: a recursive
    // caller (jansson's `do_dump` calling `snprintf`) or a huge one (bzip2's
    // `sendMTFValues` calling `fprintf`) left the call standing and the
    // program rejected. Its body is one call, so the stack the caps guard
    // barely grows.
    if candidate.forwards_caller_arguments {
        return true;
    }

    // `__attribute__((always_inline))` is the mirror of `noinline`: a
    // directive, not a hint, and in gcc a mandatory one -- a call it cannot
    // splice is an error, never a call left standing. So it is answered
    // before anything below: the opt-level bail (gcc honours it at `-O0`),
    // the size heuristics, and c17's own caps on the caller's size and on a
    // recursive caller's stack. Those caps left calls the program cannot
    // link: the kernel's FORTIFY helpers are `extern inline` `gnu_inline`
    // with no out-of-line copy anywhere, and a static-key `"i"(&key)`
    // operand is a constant only once spliced, in any recursive function of
    // a few hundred instructions. Only what makes a splice impossible --
    // `cannot_be_inlined`, above -- refuses one.
    //
    // c17's frames are larger than gcc's, so splicing into a deep recursive
    // caller costs more stack than gcc's copy does; CPython's
    // `Include/pyport.h` documents the same trade under gcc at -O0.
    if candidate.is_always_inline {
        return true;
    }

    // Consuming a `va_list` is safe to splice, but it is only done on request.
    // Lifting the restriction generally would make every small `va_list`
    // helper inlinable at -O2 -- a large new surface for no correctness gain.
    if candidate.consumes_va_list {
        return false;
    }

    // An interposable definition -- `weak`, or exported from a shared
    // object -- may not be the one the call reaches, so this body is not
    // authoritative and splicing it in is a miscompile whenever the two
    // differ.
    //
    // After `always_inline`, deliberately: the attribute on a weak function
    // is a contradiction the program asked for explicitly, and gcc resolves
    // it in favour of the attribute.
    if candidate.is_interposable {
        return false;
    }

    // At -O0, inline nothing but the `always_inline` functions.
    if !opt.inlines_generally() {
        return false;
    }

    // A tiny frame-free accessor (e.g. `return p->tok;` or `p->pos++`) adds no
    // stack frame and no appreciable code size over the call it replaces, so
    // exempt it from the caller-size, recursive-stack, and growth caps.
    if candidate.never_grows() {
        return true;
    }

    // Hard cap for extreme outliers (eval loops, autogenerated code).
    // c17-specific: without register promotion, every inlined copy adds
    // ~8 bytes of stack. Functions with 5000+ instructions already have
    // large frames; inlining makes them worse. See HARD_CALLER_SIZE_CAP.
    if caller_size > HARD_CALLER_SIZE_CAP {
        return false;
    }

    // Recursive callers: allow inlining only if estimated stack is small.
    // LLVM uses 1024 bytes. We estimate stack as ~8 bytes per instruction
    // (conservative: most instructions don't need stack, but addr-taken
    // locals and spills add up in c17's current register allocator).
    if caller_is_recursive {
        let estimated_stack = caller_size * 8;
        if estimated_stack > RECURSIVE_CALLER_MAX_STACK {
            return false;
        }
    }

    // Check if the callee passes size thresholds for inlining desirability
    let desirable = if candidate.estimated_size <= ALWAYS_INLINE_SIZE
        || (candidate.has_inline_hint && candidate.estimated_size <= HINT_INLINE_SIZE)
    {
        true
    } else if opt.inlines_aggressively() {
        if candidate.call_count == 1 && candidate.estimated_size <= MAX_INLINE_SIZE {
            true
        } else {
            candidate.estimated_size <= ALWAYS_INLINE_SIZE * 2
        }
    } else {
        false
    };

    if !desirable {
        return false;
    }

    // Growth limit (GCC-style): once a function is "large," limit how much
    // further it can grow. Count net growth (callee minus the call overhead it
    // replaces) against the caller's pre-pass baseline.
    let new_size = caller_size + candidate.net_growth();
    let base = caller
        .original
        .max(candidate.estimated_size)
        .max(LARGE_FUNCTION_INSNS);
    let limit = base + base * LARGE_FUNCTION_GROWTH / 100;
    !(new_size > limit && new_size > LARGE_FUNCTION_INSNS)
}

/// Whether a `flatten` function splices a call to `candidate`, which is on
/// a cycle of calls when `cyclic`.
///
/// Every callee whose body can be copied and is the one that runs, however
/// large, as gcc 13 flattens: `flatten` is the program's request, so none
/// of c17's size caps applies. Never a callee on a cycle, whose splices
/// would never end -- gcc stops at the first call back into the cycle, and
/// this at the first call into it -- and never what is impossible or not
/// authoritative, for the reasons `should_inline` gives.
fn flatten_splices(candidate: &InlineCandidate, cyclic: bool) -> bool {
    !cyclic && !candidate.cannot_be_inlined() && !candidate.is_interposable
}

// Inline Context and Remapping

/// The caller's variadic arguments, for `__builtin_va_arg_pack()`.
#[derive(Default, Clone)]
struct ForwardedArgs {
    vals: Vec<PseudoId>,
    types: Vec<TypeId>,
    classes: Vec<crate::abi::ArgClass>,
}

/// Context for cloning one callee body into its caller at a single call site.
struct InlineContext<'a> {
    /// The function the callee is being copied into. Every pseudo the copy
    /// needs is allocated from it, as any other pass allocates one.
    caller: &'a mut Function,
    /// Map from callee PseudoId to caller PseudoId
    pseudo_map: HashMap<PseudoId, PseudoId>,
    /// Map from callee BasicBlockId to caller BasicBlockId
    bb_map: HashMap<BasicBlockId, BasicBlockId>,
    /// Map from global symbol names to their caller pseudo IDs within this
    /// call-site splice, so repeated mentions of the same global share one
    /// caller pseudo.
    global_sym_map: HashMap<String, PseudoId>,
    /// Next basic block ID available in the caller
    next_bb_id: u32,
    /// Arguments passed at the call site (replace Arg(n) with these)
    call_args: Vec<PseudoId>,
    /// The outer call's variadic arguments -- everything past the callee's
    /// declared parameters -- with the type and ABI class each was given.
    ///
    /// This is what `__builtin_va_arg_pack()` stands for. The three vectors
    /// are parallel and are indexed in parallel by both backends, and the
    /// classes are copied directly from the outer call's ABI classification
    /// (this pass has no `Target` to reclassify them for the target ABI).
    forwarded: ForwardedArgs,
    /// Block to jump to after inlined function returns
    return_continuation_bb: BasicBlockId,
    /// Pseudo to store return value (if any)
    return_target: Option<PseudoId>,
    /// Unique ID for this inlining (for name mangling)
    inline_id: u32,
    /// Callee function name (for name mangling)
    callee_name: String,
    /// The callee's local-variable `Sym` pseudos, by identity.
    ///
    /// Not by name: a parameter is registered under its bare name, and a
    /// global reached through a block-scope `extern` carries the same name.
    /// Keyed by name, such a global was taken for a local and mangled into
    /// `callee_inlineN_g`, which then failed to link.
    callee_local_syms: HashSet<PseudoId>,
    /// The callee's label-address symbols (`&&label`), each with the block it
    /// names, and the caller they are moving into.
    ///
    /// Such a symbol is spelled for a block *of the callee*. Kept as it was,
    /// like a global, every copy pointed back at the out-of-line body: two
    /// callers stored one address where gcc gives each its own, and a callee
    /// that was not emitted at all left the reference undefined. Each copy
    /// instead names its own clone of the block, in the caller.
    callee_labels: HashMap<String, BasicBlockId>,

    /// Callee block currently being cloned. Set per-block by
    /// `clone_callee_blocks` so the Ret handling in `clone_instruction` can
    /// record the right predecessor when materializing the return-value Phi.
    current_callee_bb: Option<BasicBlockId>,
    /// One entry per cloned single-value `Ret`:
    /// `(predecessor_block_in_caller, phisrc_target_pseudo)`.
    /// `inline_call_site` consumes this to build a single `Phi %return_target`
    /// at the head of the continuation block — restoring SSA single-def for
    /// the call's result pseudo. Without this, every cloned `Ret` would
    /// expand to `Copy %return_target = %x`, producing one shared target
    /// with multiple definitions which is not valid SSA and silently breaks
    /// downstream pseudo-merging passes (copyprop, CSE, GVN, SCCP).
    ret_arms: Vec<(BasicBlockId, PseudoId)>,
    /// Type captured from the first cloned `Ret`. All `Ret`s in a function
    /// must agree on type/size; we capture once and reuse for the Phi.
    ret_typ: Option<TypeId>,
    /// Size (in bits) captured from the first cloned `Ret`.
    ret_size: Bits,
    /// Pseudos allocated while lowering a cloned `Ret`: the PhiSource target
    /// of a value return, and the temporaries that carry an aggregate handed
    /// back by address into the result local. Added to the caller alongside
    /// the other inlined pseudos.
    ret_pseudos: Vec<Pseudo>,
    /// Value pseudos created while cloning -- a constant's value lives on its
    /// pseudo, not on the instruction, so resolving
    /// `__builtin_va_arg_pack_len()` makes one. Added to the caller with the
    /// rest.
    const_pseudos: Vec<Pseudo>,
}

impl<'a> InlineContext<'a> {
    /// A context for copying `callee` into `caller`, with a caller block
    /// numbered for each callee block, in order, and the next one for the
    /// continuation the copy returns to.
    fn new(
        caller: &'a mut Function,
        callee: &Function,
        call_args: Vec<PseudoId>,
        forwarded: ForwardedArgs,
        return_target: Option<PseudoId>,
        inline_id: u32,
    ) -> Self {
        // Collect the callee's local variable pseudos - these need renaming
        let callee_local_syms: HashSet<PseudoId> =
            callee.locals.values().map(|local| local.sym).collect();

        // The linearizer marks every block whose address is taken.
        let callee_labels = callee
            .blocks
            .iter()
            .filter(|b| b.addr_taken)
            .map(|b| (b.id.label_symbol(&callee.name), b.id))
            .collect();

        let next_bb_id = caller.fresh_block_id().0;
        let mut ctx = Self {
            caller,
            pseudo_map: HashMap::with_capacity(DEFAULT_REMAP_CAPACITY),
            bb_map: HashMap::with_capacity(DEFAULT_ORDER_CAPACITY),
            global_sym_map: HashMap::with_capacity(DEFAULT_ORDER_CAPACITY),
            next_bb_id,
            call_args,
            forwarded,
            return_continuation_bb: BasicBlockId(0),
            return_target,
            inline_id,
            callee_name: callee.name.clone(),
            callee_local_syms,
            callee_labels,
            current_callee_bb: None,
            ret_arms: Vec::new(),
            ret_typ: None,
            ret_size: Bits::ZERO,
            ret_pseudos: Vec::new(),
            const_pseudos: Vec::new(),
        };
        for bb in &callee.blocks {
            ctx.remap_bb(bb.id);
        }
        ctx.return_continuation_bb = ctx.alloc_bb_id();
        ctx
    }

    /// Allocate a new pseudo ID
    fn alloc_pseudo_id(&mut self) -> PseudoId {
        self.caller.alloc_pseudo()
    }

    /// `name`, from the callee, as this copy of it spells it in the caller.
    /// Leading dot keeps inlined locals outside the C identifier namespace so
    /// no user local variable can ever collide with an inlined copy.
    fn mangle(&self, name: &str) -> String {
        format!(".inl.{}.{}.{}", self.callee_name, self.inline_id, name)
    }

    /// Allocate a new basic block ID
    fn alloc_bb_id(&mut self) -> BasicBlockId {
        let id = BasicBlockId(self.next_bb_id);
        self.next_bb_id += 1;
        id
    }

    /// Remap a basic block ID from callee to caller space
    fn remap_bb(&mut self, callee_bb: BasicBlockId) -> BasicBlockId {
        if let Some(&mapped) = self.bb_map.get(&callee_bb) {
            return mapped;
        }

        let new_id = self.alloc_bb_id();
        self.bb_map.insert(callee_bb, new_id);
        new_id
    }

    /// Remap a pseudo from callee to caller space
    fn remap_pseudo(&mut self, callee_id: PseudoId, callee_func: &Function) -> PseudoId {
        // Check if already mapped
        if let Some(&mapped) = self.pseudo_map.get(&callee_id) {
            return mapped;
        }

        // Find the pseudo in callee
        let callee_pseudo = callee_func.get_pseudo(callee_id);

        let new_id = match callee_pseudo.map(|p| &p.kind) {
            // Arguments: substitute with call site arguments
            Some(PseudoKind::Arg(n)) => {
                let arg_idx = *n as usize;
                if arg_idx < self.call_args.len() {
                    let mapped = self.call_args[arg_idx];
                    self.pseudo_map.insert(callee_id, mapped);
                    return mapped;
                } else {
                    // Missing argument (e.g. an unprototyped / K&R call with
                    // fewer arguments than callee parameters): materialized as
                    // `PseudoKind::Undef` by `clone_callee_pseudos`.
                    self.alloc_pseudo_id()
                }
            }
            // A label address is renamed for this copy, so it is never the
            // same symbol as anything the caller already holds.
            Some(PseudoKind::Sym(name)) if self.callee_labels.contains_key(name) => {
                self.alloc_pseudo_id()
            }
            // Global symbols: ensure same name maps to same ID across multiple inlinings
            // This is critical when a function is inlined multiple times and references
            // the same global variable - all references must point to the same pseudo
            Some(PseudoKind::Sym(name)) if !self.callee_local_syms.contains(&callee_id) => {
                if let Some(&existing_id) = self.global_sym_map.get(name) {
                    self.pseudo_map.insert(callee_id, existing_id);
                    return existing_id;
                }
                let new_id = self.alloc_pseudo_id();
                self.global_sym_map.insert(name.clone(), new_id);
                new_id
            }
            // For all other kinds, allocate new ID
            _ => self.alloc_pseudo_id(),
        };

        self.pseudo_map.insert(callee_id, new_id);
        new_id
    }

    /// Create a remapped copy of a pseudo
    fn clone_pseudo(&mut self, callee_pseudo: &Pseudo, callee_func: &Function) -> Pseudo {
        let new_id = self.remap_pseudo(callee_pseudo.id, callee_func);

        let new_kind = match &callee_pseudo.kind {
            PseudoKind::Arg(n) => {
                debug_assert!(
                    (*n as usize) >= self.call_args.len(),
                    "clone_callee_pseudos skips supplied Arg pseudos before calling clone_pseudo"
                );
                PseudoKind::Undef
            }
            PseudoKind::Sym(name) => {
                // Only mangle local variable names - keep global symbols unchanged
                if let Some(bb) = self.callee_labels.get(name).copied() {
                    let bb = self.remap_bb(bb);
                    PseudoKind::Sym(bb.label_symbol(&self.caller.name))
                } else if self.callee_local_syms.contains(&callee_pseudo.id) {
                    PseudoKind::Sym(self.mangle(name))
                } else {
                    // Global symbol - keep original name
                    PseudoKind::Sym(name.clone())
                }
            }
            PseudoKind::Reg(nr) => PseudoKind::Reg(*nr),
            PseudoKind::Phi(nr) => PseudoKind::Phi(*nr),
            PseudoKind::Val(v) => PseudoKind::Val(*v),
            PseudoKind::FVal(v) => PseudoKind::FVal(*v),
            PseudoKind::Void => PseudoKind::Void,
            PseudoKind::Undef => PseudoKind::Undef,
        };

        let new_name = callee_pseudo.name.as_ref().map(|n| self.mangle(n));

        Pseudo {
            id: new_id,
            kind: new_kind,
            name: new_name,
        }
    }
}

// Instruction Cloning

/// Clone an instruction with remapped pseudos and basic blocks
fn clone_instruction(
    ctx: &mut InlineContext,
    insn: &Instruction,
    callee_func: &Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    match insn.op {
        // Entry instruction: skip (caller already has its own)
        Opcode::Entry => vec![],

        Opcode::Ret => clone_ret(ctx, insn, callee_func, types),

        // `__builtin_va_arg_pack_len()`: how many arguments the pack stands
        // for, which is a constant now that the call site is known.
        Opcode::VaArgPackLen => {
            let count = ctx.forwarded.vals.len() as i128;
            let target = match insn.target().map(|t| ctx.remap_pseudo(t, callee_func)) {
                Some(t) => t,
                None => return Vec::new(),
            };
            // A constant carries its value on the pseudo, so the pseudo has
            // to be replaced rather than reused.
            ctx.const_pseudos.push(Pseudo::val(target, count));
            let typ = insn
                .typ()
                .expect("the linearizer types every va_arg_pack_len as int");
            vec![Instruction::set_val(target, typ, insn.size)]
        }

        // SymAddr on an Arg pseudo: after inlining, the Arg maps to call_args[n]
        // which already holds the struct address (for MEMORY-class structs).
        // Convert symaddr to copy to avoid taking address-of-address.
        Opcode::SymAddr
            if insn.src.first().is_some_and(|&src| {
                matches!(
                    callee_func.get_pseudo(src).map(|p| &p.kind),
                    Some(PseudoKind::Arg(_))
                )
            }) =>
        {
            debug_assert_eq!(insn.src.len(), 1, "SymAddr should have exactly one source");
            let remapped_src = ctx.remap_pseudo(insn.src[0], callee_func);
            let mut copy_insn = Instruction::new(Opcode::Copy);
            copy_insn.set_target(insn.target().map(|t| ctx.remap_pseudo(t, callee_func)));
            copy_insn.src = super::SmallOps::from([remapped_src]);
            copy_insn.set_typ(insn.typ());
            copy_insn.size = insn.size;
            copy_insn.pos = insn.pos;
            vec![copy_insn]
        }

        _ => {
            let mut new_insn = remapped(ctx, insn, callee_func);
            if new_insn.extra().ends_with_va_arg_pack {
                splice_va_arg_pack(ctx, &mut new_insn);
            }
            vec![new_insn]
        }
    }
}

/// `insn` in the caller's numbering: every pseudo and every block it names
/// remapped, and everything else -- width, type, position, switch cases, asm
/// operands -- as it was.
///
/// Copied whole and then renamed through the instruction's own slot walks,
/// because rebuilding an instruction field by field drops whatever field the
/// copy forgets: that is how an inlined switch once lost its operation width
/// and an inlined `asm goto` kept the callee's label blocks.
fn remapped(ctx: &mut InlineContext, insn: &Instruction, callee_func: &Function) -> Instruction {
    let mut new_insn = insn.clone();
    new_insn.for_each_pseudo_mut(|p| *p = ctx.remap_pseudo(*p, callee_func));
    new_insn.for_each_block_mut(|b| *b = ctx.remap_bb(*b));
    new_insn
}

/// `f(a, __builtin_va_arg_pack())`: the caller's variadic arguments belong
/// on the end, and now they are known. `src`, `arg_types` and
/// `abi_info.params` are parallel and indexed in parallel by both backends,
/// so all three grow together.
fn splice_va_arg_pack(ctx: &InlineContext, call: &mut Instruction) {
    call.src.extend_from_slice(&ctx.forwarded.vals);
    call.extra_mut()
        .arg_types
        .extend_from_slice(&ctx.forwarded.types);
    if let Some(abi) = call.extra_mut().abi_info.as_mut() {
        abi.params.extend_from_slice(&ctx.forwarded.classes);
    }
    // Anything spliced in is variadic by construction: it came from past the
    // callee's declared parameters. If the inner call had no variadic tail of
    // its own, one starts here.
    let fixed = call.src.len() - ctx.forwarded.vals.len();
    call.extra_mut().variadic_arg_start =
        Some(call.extra().variadic_arg_start.unwrap_or(fixed).min(fixed));
    call.extra_mut().ends_with_va_arg_pack = false;
}

/// Return instruction: convert to phi-source/stores + branch to continuation.
///
/// For a single-value `Ret`, every cloned return path contributes to a
/// single Phi at the continuation block whose target is the caller's
/// `return_target`. We emit a PhiSource here in the predecessor; the
/// matching Phi is materialized by `inline_call_site` after all blocks
/// are cloned.
///
/// An aggregate returned in registers takes neither path: the call's
/// result slot is a local, and the returned bytes are written into it.
/// Two-register form, both halves are stored there; address form
/// (`returns_aggregate_address`), the bytes are copied there. The Sym
/// itself remains single-defined (it is the local's address); the
/// stores are side-effecting writes to memory and do not violate SSA.
fn clone_ret(
    ctx: &mut InlineContext,
    insn: &Instruction,
    callee_func: &Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let mut result = Vec::new();

    if let Some(ret_val) = insn.src.first() {
        if let Some(target) = ctx.return_target {
            if insn.returns_two_regs() && insn.src.len() >= 2 {
                // Two-register struct return: store both halves to the
                // result local. The target is a __2reg_N local symbol;
                // low half goes at offset 0, high half at offset 8.
                let remapped_low = ctx.remap_pseudo(insn.src[0], callee_func);
                let remapped_high = ctx.remap_pseudo(insn.src[1], callee_func);

                let high_bits = Bits::new(match insn.size.get().checked_sub(64) {
                    Some(rest) if rest > 0 => rest.min(64),
                    _ => 64,
                });
                let low_typ = types
                    .unsigned_of_size(8)
                    .or(insn.typ())
                    .unwrap_or(types.ulong_id);
                let high_typ = types
                    .unsigned_of_size(high_bits.bytes_exact() as usize)
                    .or(insn.typ())
                    .unwrap_or(types.ulong_id);

                let mut store_low =
                    Instruction::store(remapped_low, target, 0, low_typ, Bits::new(64));
                store_low.pos = insn.pos;
                result.push(store_low);

                let mut store_high =
                    Instruction::store(remapped_high, target, 8, high_typ, high_bits);
                store_high.pos = insn.pos;
                result.push(store_high);
            } else if insn.returns_aggregate_address() || callee_func.ret_is_address {
                // The callee hands back the address of an aggregate or `_Complex`
                // return value; copy its bytes into the caller's result local
                // (`__2reg` / `__cret`) using real integer chunk types.
                let src_addr = ctx.remap_pseudo(*ret_val, callee_func);
                let fallback_typ = insn.typ().unwrap_or(types.ulong_id);
                let copy = memexpand::chunk_copy(
                    src_addr,
                    target,
                    0,
                    ByteSize::new(u64::from(insn.size.bytes_exact())),
                    |chunk| {
                        types
                            .unsigned_of_size(chunk.bytes() as usize)
                            .unwrap_or(fallback_typ)
                    },
                    || {
                        let temp = ctx.alloc_pseudo_id();
                        ctx.ret_pseudos.push(Pseudo::undef(temp));
                        temp
                    },
                );
                result.extend(copy.into_iter().map(|mut i| {
                    i.pos = insn.pos;
                    i
                }));
            } else {
                // Single-value return: emit PhiSource in the predecessor
                // and record the arm for `inline_call_site` to assemble
                // into a Phi at the continuation block.
                let remapped_val = ctx.remap_pseudo(*ret_val, callee_func);
                let pred_bb_in_caller = ctx
                    .current_callee_bb
                    .and_then(|cb| ctx.bb_map.get(&cb).copied())
                    .expect(
                        "clone_callee_blocks must set current_callee_bb \
                         before cloning a Ret",
                    );
                let phisrc_target = ctx.alloc_pseudo_id();
                ctx.ret_pseudos
                    .push(Pseudo::phi(phisrc_target, phisrc_target.0));

                let typ = insn.typ().unwrap_or(TypeId::INVALID);
                let mut phisrc =
                    Instruction::phi_source(phisrc_target, remapped_val, typ, insn.size);
                *phisrc.phi_list_mut() = vec![(ctx.return_continuation_bb, target)];
                phisrc.pos = insn.pos;
                result.push(phisrc);

                ctx.ret_arms.push((pred_bb_in_caller, phisrc_target));
                if ctx.ret_typ.is_none() {
                    ctx.ret_typ = insn.typ();
                    ctx.ret_size = insn.size;
                }
            }
        }
    }

    // Branch to continuation
    let mut br_insn = Instruction::new(Opcode::Br);
    br_insn.set_bb_true(Some(ctx.return_continuation_bb));
    result.push(br_insn);

    result
}

// Call Site Inlining

/// Clone all callee basic blocks into the inline context, remapping instructions.
fn clone_callee_blocks(
    ctx: &mut InlineContext,
    callee: &Function,
    types: &TypeTable,
) -> Vec<BasicBlock> {
    let mut blocks = Vec::with_capacity(callee.blocks.len());
    for callee_bb in &callee.blocks {
        let new_bb_id = ctx.bb_map[&callee_bb.id];
        // No edges yet: `wire_cfg` records them once the block is in the
        // caller, from the instructions.
        let mut new_bb = BasicBlock::new(new_bb_id);
        new_bb.addr_taken = callee_bb.addr_taken;
        // Tell clone_instruction which callee block these instructions belong
        // to. Ret handling needs this to record the predecessor block in the
        // caller's CFG when contributing to the return-value Phi.
        ctx.current_callee_bb = Some(callee_bb.id);
        for insn in &callee_bb.insns {
            let cloned = clone_instruction(ctx, insn, callee, types);
            // A callee `Ret` lowers to `PhiSource + Br cont`.
            // The `Br` is a terminator. If the callee block holds further
            // instructions after that `Ret` (e.g. an unreachable fallback
            // `return 0;` in `#ifdef`-fenced code, or `__builtin_unreachable`
            // after `return`), continuing to clone them would produce a
            // single block with multiple `Br` terminators — and the
            // subsequent `lower.rs::insert_before_terminator` would place
            // phi-elimination copies before the *last* `Br`, leaving them
            // unreached at runtime. The Phi at the continuation would then
            // read an undefined value. Truncate at the first cloned `Ret`.
            let cloned_was_ret = insn.op == Opcode::Ret;
            for new_insn in cloned {
                new_bb.insns.push(new_insn);
            }
            if cloned_was_ret {
                break;
            }
        }
        new_bb.label = Some(ctx.mangle(&format!("bb{}", callee_bb.id.0)));
        blocks.push(new_bb);
    }
    ctx.current_callee_bb = None;
    blocks
}

/// Clone callee pseudos that were used during instruction cloning.
fn clone_callee_pseudos(ctx: &mut InlineContext, callee: &Function) -> Vec<Pseudo> {
    let mut pseudos = Vec::with_capacity(callee.pseudos.len());
    for callee_pseudo in &callee.pseudos {
        if let PseudoKind::Arg(n) = callee_pseudo.kind {
            if (n as usize) < ctx.call_args.len() {
                continue;
            }
        }
        if ctx.pseudo_map.contains_key(&callee_pseudo.id) {
            let new_pseudo = ctx.clone_pseudo(callee_pseudo, callee);
            if !ctx.caller.has_pseudo(new_pseudo.id) {
                pseudos.push(new_pseudo);
            }
        }
    }
    pseudos
}

/// Split the caller's basic block at the call site.
///
/// Replaces the call instruction with a branch to the inlined entry,
/// returns a continuation block containing the instructions after the call.
fn split_caller_at_call(
    caller: &mut Function,
    call_bb_idx: usize,
    call_insn_idx: usize,
    inlined_entry: BasicBlockId,
    continuation_bb_id: BasicBlockId,
    inline_id: u32,
) -> BasicBlock {
    let call_bb = &mut caller.blocks[call_bb_idx];
    let after_call_insns: Vec<Instruction> = call_bb.insns.drain((call_insn_idx + 1)..).collect();
    call_bb.insns[call_insn_idx] = {
        let mut br = Instruction::new(Opcode::Br);
        br.set_bb_true(Some(inlined_entry));
        br
    };
    let mut continuation_bb = BasicBlock::new(continuation_bb_id);
    continuation_bb.insns = after_call_insns;
    continuation_bb.label = Some(format!("inline{}_cont", inline_id));
    continuation_bb
}

/// Whether inlining `callee` at `call` would hand its caller's arguments
/// on through `__builtin_va_arg_pack()` to a call of a different calling
/// convention.
///
/// The forwarded arguments are as `call`'s convention passes them -- a Win64
/// three-byte struct as a pointer to a copy, a System V one as its bits --
/// and their classifications were made under it, so splicing them into a
/// call of another convention would describe them wrongly. That call is
/// left alone.
fn forwards_across_conventions(call: &Instruction, callee: &Function) -> bool {
    let conv = |insn: &Instruction| insn.extra().abi_info.as_ref().map(|ai| ai.conv);
    let outer = conv(call);
    callee.blocks.iter().flat_map(|b| &b.insns).any(|insn| {
        insn.op == Opcode::Call && insn.extra().ends_with_va_arg_pack && conv(insn) != outer
    })
}

/// Inline a specific call site
/// Returns true if inlining was performed
fn inline_call_site(
    caller: &mut Function,
    call_bb_idx: usize,
    call_insn_idx: usize,
    callee: &Function,
    types: &TypeTable,
    inline_counter: &mut u32,
) -> bool {
    let call_bb = &caller.blocks[call_bb_idx];
    let call_insn = &call_bb.insns[call_insn_idx];
    if call_insn.op != Opcode::Call {
        return false;
    }
    // Wait until this caller is itself inlined and `splice_va_arg_pack`
    // resolves the trailing `__builtin_va_arg_pack()` before inlining the
    // inner call; otherwise the inner callee sees an incomplete variadic tail.
    if call_insn.extra().ends_with_va_arg_pack {
        return false;
    }
    if forwards_across_conventions(call_insn, callee) {
        return false;
    }
    // A copied operation must keep its rounding guarantee in its new body.
    if callee.fp_rounding == crate::float::FpRounding::Dynamic {
        caller.fp_rounding = callee.fp_rounding;
    }
    let call_args = call_insn.src.clone();
    let return_target = call_insn.target();
    let landing_pad = call_insn.extra().landing_pad;
    let forwarded = forwarded_args(call_insn, callee);
    let call_bb_id = call_bb.id;

    let inline_id = *inline_counter;
    *inline_counter += 1;
    let mut ctx = InlineContext::new(
        caller,
        callee,
        call_args.to_vec(),
        forwarded,
        return_target,
        inline_id,
    );
    let mut inlined_blocks = clone_callee_blocks(&mut ctx, callee, types);
    let inlined_pseudos = clone_callee_pseudos(&mut ctx, callee);
    let copy_temps = emit_implicit_param_copies(&mut ctx, callee, &mut inlined_blocks);
    let stack_mark = alloca_stack_mark(&mut ctx, callee);

    let inlined_entry = ctx.bb_map[&callee.entry];
    let mut continuation_bb = split_caller_at_call(
        ctx.caller,
        call_bb_idx,
        call_insn_idx,
        inlined_entry,
        ctx.return_continuation_bb,
        ctx.inline_id,
    );
    build_return_phi(&ctx, &mut continuation_bb);
    end_inlined_lifetimes(&ctx, callee, &mut continuation_bb);
    if let Some(mark) = stack_mark {
        bracket_alloca(ctx.caller, call_bb_idx, &mut continuation_bb, mark);
    }

    let body: Vec<BasicBlockId> = inlined_blocks.iter().map(|b| b.id).collect();
    for block in inlined_blocks {
        ctx.caller.add_block(block);
    }
    ctx.caller.add_block(continuation_bb);
    wire_cfg(
        ctx.caller,
        call_bb_id,
        &body,
        inlined_entry,
        ctx.return_continuation_bb,
    );
    // An unwind out of the body passes through the call's cleanups.
    if let Some(pad) = landing_pad {
        ctx.caller.remove_edge(ctx.return_continuation_bb, pad);
        ctx.caller.unwind_calls_to(&body, pad);
    }

    // The copy's label addresses now name blocks of the caller, which takes
    // on everything that means -- memory analysis gives up on it, and a
    // later inlining of the caller renames them again.
    ctx.caller.takes_label_addr |= callee.takes_label_addr;

    add_inlined_pseudos(&mut ctx, inlined_pseudos, copy_temps, stack_mark);
    add_inlined_locals(&mut ctx, callee);
    true
}

/// Everything the caller passed past the callee's declared parameters: what
/// `__builtin_va_arg_pack()` inside the callee stands for. Its type and ABI
/// class come directly from the outer call's ABI classification.
fn forwarded_args(call: &Instruction, callee: &Function) -> ForwardedArgs {
    let first = callee.params.len();
    let classes = call
        .extra()
        .abi_info
        .as_ref()
        .map(|abi| abi.params.clone())
        .unwrap_or_default();
    ForwardedArgs {
        vals: call.src.get(first..).unwrap_or_default().to_vec(),
        types: call
            .extra()
            .arg_types
            .get(first..)
            .unwrap_or_default()
            .to_vec(),
        classes: classes.get(first..).unwrap_or_default().to_vec(),
    }
}

/// Fill the callee's implicit parameters (complex and two-SSE struct
/// parameters) at the head of its copied entry block. Called out of line,
/// the backend prologue fills them; inlined, they are copied explicitly from
/// the caller's argument. Returns the temporaries the copies move through.
fn emit_implicit_param_copies(
    ctx: &mut InlineContext,
    callee: &Function,
    blocks: &mut [BasicBlock],
) -> Vec<Pseudo> {
    let mut temps = Vec::new();
    if callee.implicit_param_copies.is_empty() {
        return temps;
    }
    let entry = ctx.bb_map[&callee.entry];
    let Some(entry_block) = blocks.iter_mut().find(|b| b.id == entry) else {
        return temps;
    };
    let mut copies = Vec::new();
    for copy in &callee.implicit_param_copies {
        copies.extend(implicit_param_copy(ctx, callee, copy, &mut temps));
    }
    let at = entry_block
        .insns
        .iter()
        .position(|i| i.op != Opcode::Nop)
        .unwrap_or(0);
    entry_block.insns.splice(at..at, copies);
    temps
}

/// The instructions that fill one implicit parameter, allocating each
/// temporary they need into `temps`.
fn implicit_param_copy(
    ctx: &mut InlineContext,
    callee: &Function,
    copy: &super::ImplicitParamCopy,
    temps: &mut Vec<Pseudo>,
) -> Vec<Instruction> {
    let Some(&call_arg) = ctx.call_args.get(copy.arg_index as usize) else {
        return Vec::new();
    };
    let local = ctx.remap_pseudo(copy.local_sym, callee);

    // An aggregate that fits in one register travels *as* its value: the
    // argument pseudo holds the data, not a pointer to it, so loading
    // through it would dereference the data as an address. Anything larger
    // travels by address, which is what the chunked copy below assumes.
    //
    // Size alone does not decide it. A `_Complex` travels by address at
    // every size, so the eight-byte `float _Complex` has to take the copy
    // even though a same-sized struct does not -- keying on size stored the
    // pointer into the local and the inlined body read it as a pair of
    // floats.
    if !copy.arg_is_address && matches!(copy.size_bytes.get(), 1 | 2 | 4 | 8) {
        let bits = copy
            .size_bytes
            .bits()
            .expect("eight bytes or fewer have a value width");
        return vec![Instruction::store(
            call_arg,
            local,
            0,
            copy.qword_type,
            bits,
        )];
    }

    // The shared 8/4/2/1 descent, in the chunks every other block move in
    // the compiler uses. Stepping 8 to `size_bytes` instead rounds the size
    // *up*: a 12-byte `struct P { float x, y, z; }` moved 16 bytes,
    // over-reading the caller's argument and over-writing the callee's local.
    //
    // No upper bound here, deliberately: unlike a copy the program wrote,
    // `size_bytes` is at most 32 -- a `long double _Complex` -- because only
    // a complex value or a two-register aggregate is recorded as an implicit
    // parameter copy. So the unroll cannot run away and needs no
    // `memexpand::INLINE_LIMIT_BYTES` cap. `qword_type` stays the access type,
    // matching the register-sized case above.
    memexpand::chunk_copy(
        call_arg,
        local,
        0,
        copy.size_bytes,
        |_| copy.qword_type,
        || {
            let temp = ctx.alloc_pseudo_id();
            temps.push(Pseudo::undef(temp));
            temp
        },
    )
}

/// A pseudo to save the stack pointer in, with its type and width, when the
/// callee `alloca`s.
///
/// A call to a function that `alloca`s releases that memory when it
/// returns. Spliced into the caller, the allocation would instead live
/// until the *caller* returns -- so `for (...) use(n);` with an `alloca`
/// inside `use` would take another bite of the stack every iteration and
/// eventually overflow, where the real call reused the same space. So the
/// inlined body is bracketed with a stack-pointer save and restore
/// (`bracket_alloca`), which is exactly the lifetime the call had.
///
/// The pointer type and width come directly from the callee's own `Alloca`,
/// which is what a saved stack pointer is.
fn alloca_stack_mark(ctx: &mut InlineContext, callee: &Function) -> Option<StackMark> {
    let alloca = callee
        .blocks
        .iter()
        .flat_map(|b| &b.insns)
        .find(|i| i.op == Opcode::Alloca)?;
    let typ = alloca.typ()?;
    Some(StackMark {
        pseudo: ctx.alloc_pseudo_id(),
        typ,
        size: alloca.size,
    })
}

/// Where an inlined body that `alloca`s saves the stack pointer.
#[derive(Clone, Copy)]
struct StackMark {
    pseudo: PseudoId,
    typ: TypeId,
    size: Bits,
}

/// Save the stack pointer into `mark` just before the call block's branch
/// into the body, and restore it at the head of the continuation.
fn bracket_alloca(
    caller: &mut Function,
    call_bb_idx: usize,
    continuation_bb: &mut BasicBlock,
    mark: StackMark,
) {
    // Before the branch into the body, which `split_caller_at_call` has
    // just put where the call was.
    let call_bb = &mut caller.blocks[call_bb_idx];
    let at = call_bb.insns.len().saturating_sub(1);
    call_bb.insns.insert(
        at,
        Instruction::new(Opcode::StackSave)
            .with_target(mark.pseudo)
            .with_type_and_size(mark.typ, mark.size),
    );

    // After any Phi, which has to stay at the head of the block, and before
    // everything that followed the call. Every path out of the body --
    // including an early `return` -- arrives here, so one restore covers
    // them all.
    let at = continuation_bb
        .insns
        .iter()
        .position(|i| i.op != Opcode::Phi)
        .unwrap_or(continuation_bb.insns.len());
    continuation_bb.insns.insert(
        at,
        Instruction::new(Opcode::StackRestore)
            .with_src(mark.pseudo)
            .with_type_and_size(mark.typ, mark.size),
    );
}

/// Materialize the return-value Phi at the head of the continuation block.
///
/// Each cloned single-value `Ret` emitted a PhiSource in its predecessor
/// and recorded an arm in `ctx.ret_arms`. One Phi at the continuation joins
/// all those arms, which keeps the call's result pseudo single-defined.
///
/// None when there are no arms (the callee never returns; e.g. it ends in
/// `abort()` or an infinite loop) or the call had no result target.
fn build_return_phi(ctx: &InlineContext, continuation_bb: &mut BasicBlock) {
    let Some(target) = ctx.return_target else {
        return;
    };
    if ctx.ret_arms.is_empty() {
        return;
    }
    let typ = ctx.ret_typ.unwrap_or(TypeId::INVALID);
    let mut phi = Instruction::phi(target, typ, ctx.ret_size);
    *phi.phi_list_mut() = ctx.ret_arms.clone();
    continuation_bb.insns.insert(0, phi);
}

/// End the lifetime of every copied local where the copied body returns,
/// as the call's own frame ended there.
///
/// The callee's outermost locals carry no `LifetimeEnd` of their own -- a
/// return ends them -- so without one here each copy stayed live from its
/// first mention to the end of the caller: no two copies' slots could be
/// shared, and the allocator's per-block lifetime sets grew with blocks
/// times copies, which made compile time quadratic in the number of calls
/// spliced into one function.
fn end_inlined_lifetimes(ctx: &InlineContext, callee: &Function, continuation: &mut BasicBlock) {
    let at = continuation
        .insns
        .iter()
        .position(|i| i.op != Opcode::Phi)
        .unwrap_or(continuation.insns.len());
    let mut ends: Vec<PseudoId> = callee
        .locals
        .values()
        .filter_map(|local| ctx.pseudo_map.get(&local.sym).copied())
        .collect();
    ends.sort_unstable();
    continuation
        .insns
        .splice(at..at, ends.into_iter().map(Instruction::lifetime_end));
}

/// Record the edges of the spliced body, once its blocks are in `caller`.
///
/// The continuation took over the call block's terminator, so it takes over
/// its successors; the call block now branches only to the body's entry;
/// and every copied block's edges are the ones its instructions name -- a
/// cloned `Ret` among them, now a branch to the continuation. An inlined
/// callee has no computed `goto` (`InlineCandidate::cannot_be_inlined`), so every copied
/// block names its successors.
///
/// The call-block edge is recorded last, so the body's entry lists its
/// predecessors from inside the body first.
fn wire_cfg(
    caller: &mut Function,
    call_bb: BasicBlockId,
    body: &[BasicBlockId],
    entry: BasicBlockId,
    continuation: BasicBlockId,
) {
    caller.move_successors(call_bb, continuation);
    for &b in body {
        let succs = caller
            .get_block(b)
            .and_then(BasicBlock::named_successors)
            .expect("an inlined block names its successors");
        for s in succs {
            caller.add_edge(b, s);
        }
    }
    caller.add_edge(call_bb, entry);
}

/// Register in the caller every pseudo the copy introduced: the cloned
/// callee pseudos, the implicit-parameter copy temporaries, the saved stack
/// pointer, the constants made while cloning, and what the cloned returns
/// allocated.
fn add_inlined_pseudos(
    ctx: &mut InlineContext,
    cloned: Vec<Pseudo>,
    copy_temps: Vec<Pseudo>,
    stack_mark: Option<StackMark>,
) {
    for pseudo in cloned.into_iter().chain(copy_temps) {
        ctx.caller.add_pseudo(pseudo);
    }
    if let Some(mark) = stack_mark {
        ctx.caller.add_pseudo(Pseudo::undef(mark.pseudo));
    }
    // A constant replaces the placeholder the clone made for the same id.
    for pseudo in std::mem::take(&mut ctx.const_pseudos) {
        ctx.caller.replace_pseudo(pseudo);
    }
    // PhiSource targets, and the temporaries of an aggregate copied into the
    // result local.
    for pseudo in std::mem::take(&mut ctx.ret_pseudos) {
        if !ctx.caller.has_pseudo(pseudo.id) {
            ctx.caller.add_pseudo(pseudo);
        }
    }
}

/// Add the callee's locals to the caller's under their mangled names, so
/// regalloc treats them as stack-allocated locals rather than global
/// symbols.
fn add_inlined_locals(ctx: &mut InlineContext, callee: &Function) {
    for (local_name, local_var) in &callee.locals {
        let Some(&new_sym) = ctx.pseudo_map.get(&local_var.sym) else {
            continue;
        };
        let decl_block = local_var
            .decl_block
            .and_then(|bb| ctx.bb_map.get(&bb).copied());
        let name = ctx.mangle(local_name);
        ctx.caller.locals.insert(
            name,
            super::LocalVar {
                sym: new_sym,
                typ: local_var.typ,
                decl_block,
                explicit_align: local_var.explicit_align,
                synthetic: true,
            },
        );
    }
}

// Block Reordering (layout heuristic after splicing an inlined body)

/// Reorder blocks of a function that received an inlined body in BFS order
/// from `func.entry` so spliced callee blocks stay contiguous with the call
/// site and `blocks[0].id == func.entry`.
fn reorder_blocks_topologically(func: &mut Function) {
    if func.blocks.is_empty() {
        return;
    }

    // Build a map of block ID to block
    let block_map: HashMap<BasicBlockId, usize> = func
        .blocks
        .iter()
        .enumerate()
        .map(|(i, b)| (b.id, i))
        .collect();

    // BFS from entry to get reachable blocks in control flow order
    let mut visited: HashSet<BasicBlockId> = HashSet::with_capacity(func.blocks.len());
    let mut order: Vec<BasicBlockId> = Vec::with_capacity(func.blocks.len());
    let mut queue: std::collections::VecDeque<BasicBlockId> =
        std::collections::VecDeque::with_capacity(DEFAULT_ORDER_CAPACITY);

    queue.push_back(func.entry);

    while let Some(bb_id) = queue.pop_front() {
        if visited.contains(&bb_id) {
            continue;
        }
        visited.insert(bb_id);
        order.push(bb_id);

        // Get successors from the block's children
        if let Some(&idx) = block_map.get(&bb_id) {
            for &child_id in &func.blocks[idx].children {
                if !visited.contains(&child_id) {
                    queue.push_back(child_id);
                }
            }
        }
    }

    // Include any unreachable blocks at the end (shouldn't happen, but be safe)
    for block in &func.blocks {
        if !visited.contains(&block.id) {
            order.push(block.id);
        }
    }

    // Reorder blocks according to the computed order without cloning.
    let mut slots: Vec<Option<BasicBlock>> = func.blocks.drain(..).map(Some).collect();
    let mut new_blocks: Vec<BasicBlock> = Vec::with_capacity(slots.len());
    for bb_id in order {
        if let Some(&idx) = block_map.get(&bb_id) {
            if let Some(bb) = slots[idx].take() {
                new_blocks.push(bb);
            }
        }
    }
    func.blocks = new_blocks;
    func.rebuild_block_idx();
}

// Main Inlining Pass

/// Run the inlining pass on a module.
///
/// Runs at `-O0` too, where `should_inline` admits nothing but
/// `__attribute__((always_inline))` functions. Visits functions bottom-up by
/// call-graph SCC and updates each function's analyzed size immediately after
/// splicing into it so callers never make decisions on stale callee sizes.
pub fn run(module: &mut Module, types: &TypeTable, opt: Optimization) -> bool {
    // `flatten` asks for inlining only when optimizing, as in gcc.
    let flattening = opt.optimizes() && module.functions.iter().any(|f| f.is_flatten);
    if !opt.inlines_generally()
        && !flattening
        && !module.functions.iter().any(|f| f.is_always_inline)
    {
        remove_dead_functions(module, !opt.optimizes());
        return false;
    }

    let mut any_changed = false;
    let original_sizes: Vec<usize> = module.functions.iter().map(function_size).collect();
    let order = bottom_up_order(module);
    let name_to_idx: HashMap<String, usize> = module
        .functions
        .iter()
        .enumerate()
        .map(|(i, f)| (f.name.clone(), i))
        .collect();
    let forced_cyclic: HashSet<usize> =
        forced_inline_cycles(module).into_iter().flatten().collect();
    let cyclic: HashSet<String> = if flattening {
        call_cycles(module, |_| true)
            .into_iter()
            .flatten()
            .map(|i| module.functions[i].name.clone())
            .collect()
    } else {
        HashSet::new()
    };

    let mut inline_counter: u32 = 0;
    let mut modified_funcs: Vec<bool> = vec![false; module.functions.len()];

    for iteration in 0.. {
        let forced_only = iteration >= MAX_INLINE_ITERATIONS;
        let call_counts = build_call_count_map(module);
        let mut candidates = analyze_all_functions(module);

        let mut changed_this_iteration = false;

        // Visit functions bottom-up (callees before callers) and refresh each
        // function's candidate metrics immediately after inlining into it so
        // callers always see true post-inline sizes regardless of source order.
        for &func_idx in &order {
            let original_size = original_sizes[func_idx];
            let caller_name = module.functions[func_idx].name.clone();
            let mut caller_size = function_size(&module.functions[func_idx]);
            let caller_isa = module.functions[func_idx].isa;
            let flatten = flattening && module.functions[func_idx].is_flatten;

            let caller_is_recursive = module.functions[func_idx].blocks.iter().any(|bb| {
                bb.insns
                    .iter()
                    .any(|insn| insn.local_callee() == Some(caller_name.as_str()))
            });

            let mut call_sites: Vec<(usize, usize, usize)> = Vec::new();

            for (bb_idx, bb) in module.functions[func_idx].blocks.iter().enumerate() {
                for (insn_idx, insn) in bb.insns.iter().enumerate() {
                    if insn.extra().ends_with_va_arg_pack {
                        continue;
                    }
                    let Some(callee_name) = insn.local_callee() else {
                        continue;
                    };
                    let Some(&callee_idx) = name_to_idx.get(callee_name) else {
                        continue;
                    };
                    if let Some(candidate) = candidates.get(callee_name) {
                        if forced_only
                            && !candidate.is_always_inline
                            && !candidate.forwards_caller_arguments
                            && !flatten
                        {
                            continue;
                        }
                        let wanted = if flatten {
                            flatten_splices(candidate, cyclic.contains(callee_name))
                        } else {
                            should_inline(
                                candidate,
                                opt,
                                CallerSize {
                                    now: caller_size,
                                    original: original_size,
                                },
                                caller_is_recursive,
                            )
                        };
                        if callee_idx != func_idx
                            && isa_allows_inlining(caller_isa, candidate.isa)
                            && wanted
                        {
                            call_sites.push((bb_idx, insn_idx, callee_idx));
                            caller_size += candidate.net_growth();
                        }
                    }
                }
            }

            let mut func_changed = false;
            for (bb_idx, insn_idx, callee_idx) in call_sites.into_iter().rev() {
                let callee = module.functions[callee_idx].clone();
                if inline_call_site(
                    &mut module.functions[func_idx],
                    bb_idx,
                    insn_idx,
                    &callee,
                    types,
                    &mut inline_counter,
                ) {
                    func_changed = true;
                    changed_this_iteration = true;
                }
            }

            if func_changed {
                modified_funcs[func_idx] = true;
                let mut refreshed = analyze_function(&module.functions[func_idx], &call_counts);
                refreshed.is_recursive |= forced_cyclic.contains(&func_idx);
                refreshed.is_interposable =
                    module.functions[func_idx].is_interposable(module.exports_interposable);
                candidates.insert(caller_name, refreshed);
            }
        }

        if changed_this_iteration {
            any_changed = true;
        } else {
            break;
        }
    }

    // Reorder blocks only in functions modified by inlining.
    for (idx, &modified) in modified_funcs.iter().enumerate() {
        if modified {
            reorder_blocks_topologically(&mut module.functions[idx]);
        }
    }

    remove_dead_functions(module, !opt.optimizes());

    any_changed
}

/// Collect every function an initializer takes the address of.
pub(crate) fn collect_func_refs_from_initializer(
    init: &super::Initializer,
    func_names: &HashSet<String>,
    address_taken: &mut HashSet<String>,
) {
    init.for_each_symbol(&mut |name| {
        if func_names.contains(name) {
            address_taken.insert(name.to_string());
        }
    });
}

/// Drop `static` functions (and their orphaned static data) that no live
/// function or object still references. Called both after inlining and after
/// per-function optimization so helpers whose callers were eliminated during
/// optimization do not reach the linker.
pub fn sweep_dead_statics(module: &mut Module, only_inline: bool) {
    remove_dead_functions(module, only_inline);
}

/// Leave unreferenced storage to the normal static sweep. Any reference
/// except a direct store (including address formation) keeps the object.
pub(crate) fn drop_write_only_stores(module: &mut Module, types: &TypeTable) {
    if !module.toplevel_asm.is_empty() {
        return;
    }
    let mut dead: HashSet<_> = module
        .globals
        .iter()
        .filter(|g| {
            g.is_static
                && !g.is_thread_local
                && !g.symbol_attrs.used
                && !g.symbol_attrs.weak
                && g.symbol_attrs.section.is_none()
                && g.c_name.is_none()
                && types.is_integer(g.typ)
                && !types.contains_volatile(g.typ)
                && !types.is_atomic(g.typ)
        })
        .map(|g| g.name.as_str())
        .collect();
    if dead.is_empty() {
        return;
    }
    for g in &module.globals {
        g.init.for_each_symbol(&mut |name| {
            dead.remove(name);
        });
    }
    for a in &module.aliases {
        dead.remove(a.target.as_str());
    }
    let mut stores = Vec::new();
    for (fi, f) in module.functions.iter().enumerate() {
        for (bi, b) in f.blocks.iter().enumerate() {
            for (ii, i) in b.insns.iter().enumerate() {
                if i.op == Opcode::Asm {
                    return;
                }
                for p in i.mentioned() {
                    let Some(name) = f.global_sym_name(p) else {
                        continue;
                    };
                    if !dead.contains(name) {
                        continue;
                    }
                    if i.op == Opcode::Store
                        && i.src.first() == Some(&p)
                        && !i.src[1..].contains(&p)
                        && !i.is_volatile_access()
                    {
                        stores.push((fi, bi, ii, name.to_owned()))
                    } else {
                        dead.remove(name);
                    }
                }
            }
        }
    }
    for (fi, bi, ii, name) in stores {
        if dead.contains(name.as_str()) {
            module.functions[fi].blocks[bi].insns[ii] = Instruction::new(Opcode::Nop);
        }
    }
}

/// Remove functions that are static and have no callers -- with
/// `only_inline`, only those declared `inline`.
fn remove_dead_functions(module: &mut Module, only_inline: bool) {
    // A reference held only by a function that is itself about to go is not
    // a reference: an unreferenced `bar` calling `foo` does not keep `foo`,
    // nor do two that call each other (`live_functions`).
    //
    // The block-scope statics of a removed function go with it unless
    // something that stays still names them -- an inlined copy of the body
    // does -- or they are `used`. Their initializers are references in turn,
    // so removing one may free a function, and the loop runs on. Above -O0
    // every static object is such a candidate, as gcc drops any it finds
    // unreferenced; at -O0 gcc emits each file-scope one regardless.
    let mut orphans: HashSet<String> = if only_inline {
        HashSet::new()
    } else {
        module
            .globals
            .iter()
            .filter(|g| g.is_static)
            .map(|g| g.name.clone())
            .collect()
    };
    let is_root = |f: &Function| {
        f.name == "main"
            || !f.is_static
            || (only_inline && !f.is_inline)
            // `__attribute__((used))` means exactly "keep this even though
            // nothing refers to it".
            || f.symbol_attrs.used
            // A constructor or destructor is called by neither: its only
            // reference is the `.init_array` / `.fini_array` entry the
            // backend emits, which is created after this pass runs.
            || f.constructor.is_some()
            || f.destructor.is_some()
    };
    loop {
        let live = live_functions(module, is_root);
        let before = (module.functions.len(), module.globals.len());
        let mut dead_labels = HashSet::new();
        module.retain_functions(|f| {
            let keep = live.contains(&f.name);
            if !keep {
                if f.saves_label_in_static {
                    dead_labels.extend(f.blocks.iter().map(|bb| bb.id.label_symbol(&f.name)));
                }
                orphans.extend(f.static_locals.iter().cloned());
            }
            keep
        });
        remove_tables_of_dead_labels(module, dead_labels);
        remove_unreferenced_orphans(module, &mut orphans);
        if (module.functions.len(), module.globals.len()) == before {
            return;
        }
    }
}

/// Remove each of `orphans` -- static objects that may have lost their last
/// reference -- that nothing left in the module names and that is not `used`,
/// in a single O(V + E) worklist BFS.
fn remove_unreferenced_orphans(module: &mut Module, orphans: &mut HashSet<String>) {
    if orphans.is_empty() {
        return;
    }
    let global_idx: HashMap<&str, usize> = module
        .globals
        .iter()
        .enumerate()
        .map(|(i, g)| (g.name.as_str(), i))
        .collect();
    let mut kept = vec![false; module.globals.len()];
    let mut work: Vec<usize> = Vec::new();
    let mark = |name: &str, kept: &mut [bool], work: &mut Vec<usize>| {
        if let Some(&idx) = global_idx.get(name) {
            if !kept[idx] {
                kept[idx] = true;
                work.push(idx);
            }
        }
    };

    // Roots: non-orphan globals, `used` globals, aliases, and every global
    // mentioned by a surviving function.
    for (idx, g) in module.globals.iter().enumerate() {
        if !orphans.contains(&g.name) || g.symbol_attrs.used {
            kept[idx] = true;
            work.push(idx);
        }
    }
    for alias in &module.aliases {
        mark(&alias.target, &mut kept, &mut work);
    }
    for func in &module.functions {
        for insn in func.blocks.iter().flat_map(|bb| &bb.insns) {
            if insn.op == Opcode::Call {
                if let Some(name) = &insn.extra().func_name {
                    mark(name, &mut kept, &mut work);
                }
            }
            for p in insn.mentioned() {
                if let Some(name) = func.global_sym_name(p) {
                    mark(name, &mut kept, &mut work);
                }
            }
        }
    }
    while let Some(idx) = work.pop() {
        module.globals[idx].init.for_each_symbol(&mut |sym| {
            mark(sym, &mut kept, &mut work);
        });
    }

    let mut i = 0usize;
    module.retain_globals(|_| {
        let k = kept[i];
        i += 1;
        k
    });
    let left: HashSet<&str> = module.globals.iter().map(|g| g.name.as_str()).collect();
    orphans.retain(|name| left.contains(name.as_str()));
}

/// Remove the static objects that name a label of a function just removed.
///
/// `static void *t[] = {&&a}` and `static const int d[] = {&&a - &&b}` name
/// blocks that no longer exist, and the assembler rejects a reference to a
/// label nothing defines. Such an object is a static local of the removed
/// function -- `&&` names nothing at file scope, and a function that saves a
/// label in a static is never inlined -- so nothing else can refer to it but
/// another static local of the same function, which goes with it. gcc drops
/// them too.
fn remove_tables_of_dead_labels(module: &mut Module, mut dead: HashSet<String>) {
    while !dead.is_empty() {
        let mut removed = HashSet::new();
        module.retain_globals(|g| {
            let mut names_dead = false;
            g.init
                .for_each_symbol(&mut |sym| names_dead |= dead.contains(sym));
            if names_dead {
                removed.insert(g.name.clone());
            }
            !names_dead
        });
        dead = removed;
    }
}

/// The functions the program can reach: each one `is_root` keeps for its own
/// sake, and each one a global, an alias or a reachable function refers to.
/// Runs a single O(V + E) worklist BFS so each reachable function is scanned
/// once instead of once per call-graph depth.
fn live_functions(module: &Module, is_root: impl Fn(&Function) -> bool) -> HashSet<String> {
    let name_to_idx: HashMap<&str, usize> = module
        .functions
        .iter()
        .enumerate()
        .map(|(i, f)| (f.name.as_str(), i))
        .collect();
    let mut visited = vec![false; module.functions.len()];
    let mut work: Vec<usize> = Vec::new();
    let mark = |name: &str, visited: &mut [bool], work: &mut Vec<usize>| {
        if let Some(&idx) = name_to_idx.get(name) {
            if !visited[idx] {
                visited[idx] = true;
                work.push(idx);
            }
        }
    };

    for (idx, f) in module.functions.iter().enumerate() {
        if is_root(f) {
            visited[idx] = true;
            work.push(idx);
        }
    }
    for global in &module.globals {
        global.init.for_each_symbol(&mut |sym| {
            mark(sym, &mut visited, &mut work);
        });
    }
    for alias in &module.aliases {
        mark(&alias.target, &mut visited, &mut work);
    }

    while let Some(idx) = work.pop() {
        let func = &module.functions[idx];
        for insn in func.blocks.iter().flat_map(|bb| &bb.insns) {
            if insn.op == Opcode::Call {
                if let Some(name) = &insn.extra().func_name {
                    mark(name, &mut visited, &mut work);
                }
            }
            for p in insn.mentioned() {
                if let Some(name) = func.global_sym_name(p) {
                    mark(name, &mut visited, &mut work);
                }
            }
        }
    }

    module
        .functions
        .iter()
        .enumerate()
        .filter(|&(i, _)| visited[i])
        .map(|(_, f)| f.name.clone())
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `-O<level>`, for the decisions `should_inline` reads off it.
    fn opt_at(level: u8) -> Optimization {
        Optimization::from_flag(&level.to_string()).expect("valid level")
    }
    use crate::ir::{AsmConstraint, AsmData, GlobalDef, Initializer};
    use crate::target::Target;
    use crate::types::TypeTable;

    fn make_simple_func(name: &str, is_inline: bool) -> Function {
        let types = TypeTable::new(&Target::host());
        let mut func = Function::new(name, types.int_id);
        func.is_inline = is_inline;
        func.is_static = is_inline; // inline implies static for our purposes

        // Add simple function: entry + ret 42
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));

        // Return constant
        let mut ret = Instruction::new(Opcode::Ret);
        ret.src = (vec![PseudoId(0)]).into();
        bb.insns.push(ret);

        func.add_block(bb);
        func.entry = BasicBlockId(0);

        // Add constant pseudo
        func.add_pseudo(Pseudo {
            id: PseudoId(0),
            kind: PseudoKind::Val(42),
            name: None,
        });

        func
    }

    /// A call carrying `abi_info` under `conv`, forwarding the caller's
    /// variadic arguments when `forwards`.
    fn call_under(conv: crate::abi::CallingConv, forwards: bool) -> Instruction {
        let mut call = Instruction::new(Opcode::Call);
        call.extra_mut().abi_info = Some(Box::new(crate::ir::CallAbiInfo::with_conv(
            vec![],
            crate::abi::ArgClass::Ignore,
            conv,
        )));
        call.extra_mut().ends_with_va_arg_pack = forwards;
        call
    }

    /// Arguments forwarded through `__builtin_va_arg_pack()` are as the outer
    /// call's convention passes them, so they are spliced only into a call of
    /// the same one.
    #[test]
    fn test_va_arg_pack_is_not_forwarded_across_conventions() {
        use crate::abi::CallingConv::{Win64, C};
        let mut callee = make_simple_func("fwd", true);
        callee.blocks[0].insns.insert(1, call_under(C, true));
        assert!(!forwards_across_conventions(&call_under(C, false), &callee));
        assert!(forwards_across_conventions(
            &call_under(Win64, false),
            &callee
        ));
        callee.blocks[0].insns[1].extra_mut().ends_with_va_arg_pack = false;
        assert!(!forwards_across_conventions(
            &call_under(Win64, false),
            &callee
        ));
    }

    /// Mutually recursive `__builtin_va_arg_pack()` forwarders — even when not
    /// marked `always_inline` — must be detected as a forced-inline cycle so
    /// the inliner terminates cleanly instead of looping forever.
    #[test]
    fn test_mutually_recursive_va_arg_pack_forwarders_terminate() {
        let types = TypeTable::new(&crate::target::Target::host());
        let make_forwarder = |name: &str, callee: &str| {
            let mut f = make_simple_func(name, false);
            let mut call =
                Instruction::call(None, callee, vec![], vec![], types.int_id, Bits::new(32));
            call.extra_mut().ends_with_va_arg_pack = true;
            f.blocks[0].insns.insert(1, call);
            f
        };
        let mut main_fn = make_simple_func("main", false);
        main_fn.is_static = false;
        main_fn.blocks[0].insns.insert(
            1,
            Instruction::call(None, "fwd_a", vec![], vec![], types.int_id, Bits::new(32)),
        );

        let mut module = Module::default();
        module.add_function(make_forwarder("fwd_a", "fwd_b"));
        module.add_function(make_forwarder("fwd_b", "fwd_a"));
        module.add_function(main_fn);

        assert!(
            !run(&mut module, &types, opt_at(2)),
            "cyclic forwarders must not be inlined infinitely"
        );
    }

    #[test]
    fn test_analyze_simple_function() {
        let func = make_simple_func("test", true);
        let mut module = Module::default();
        module.functions.push(func);

        let call_counts = build_call_count_map(&module);
        let candidate = analyze_function(&module.functions[0], &call_counts);

        assert!(candidate.has_inline_hint);
        assert!(!candidate.defines_varargs_frame);
        assert!(!candidate.consumes_va_list);
        assert!(!candidate.is_recursive);
        // `Entry` emits nothing; the `Ret` is the one instruction that counts.
        assert_eq!(candidate.estimated_size, 1);
        assert_eq!(candidate.call_count, 0);
    }

    #[test]
    fn test_should_inline_small_function() {
        let candidate = InlineCandidate {
            estimated_size: 5,
            has_inline_hint: false,
            is_recursive: false,
            defines_varargs_frame: false,
            consumes_va_list: false,
            has_computed_goto: false,
            saves_label_in_static: false,
            receives_nonlocal_goto: false,
            calls_returns_twice: false,
            is_interposable: false,
            call_count: 1,
            is_noinline: false,
            is_always_inline: false,
            forwards_caller_arguments: false,
            ..Default::default()
        };

        // Small function should always inline at -O1
        assert!(should_inline(
            &candidate,
            opt_at(1),
            CallerSize::unchanged(100),
            false
        ));
    }

    /// A callee that only *reads* a `va_list` splices correctly; one that
    /// builds its own variadic frame does not.
    ///
    /// Both used to set a single `uses_varargs`, which refused the first as
    /// well -- so an `always_inline` C99 inline definition taking a `va_list`
    /// was never inlined, never emitted, and its call left dangling at link.
    #[test]
    fn test_consuming_a_va_list_inlines_only_when_forced() {
        let base = InlineCandidate {
            estimated_size: 5,
            has_inline_hint: true,
            is_recursive: false,
            defines_varargs_frame: false,
            consumes_va_list: true,
            has_computed_goto: false,
            saves_label_in_static: false,
            receives_nonlocal_goto: false,
            calls_returns_twice: false,
            is_interposable: false,
            call_count: 1,
            is_noinline: false,
            is_always_inline: false,
            forwards_caller_arguments: false,
            ..Default::default()
        };

        assert!(
            !should_inline(&base, opt_at(2), CallerSize::unchanged(100), false),
            "consuming a va_list is not inlined on the size heuristics alone"
        );

        let forced = InlineCandidate {
            is_always_inline: true,
            ..base.clone()
        };
        assert!(
            should_inline(&forced, opt_at(2), CallerSize::unchanged(100), false),
            "`always_inline` over a va_list must be honoured"
        );
        assert!(
            should_inline(&forced, opt_at(0), CallerSize::unchanged(100), false),
            "and at -O0 too, as gcc does"
        );

        // Defining the frame stays a hard refusal even when forced: `va_start`
        // reads the enclosing function's save area, which no splice carries.
        let defines = InlineCandidate {
            defines_varargs_frame: true,
            is_always_inline: true,
            ..base.clone()
        };
        assert!(!should_inline(
            &defines,
            opt_at(2),
            CallerSize::unchanged(100),
            false
        ));
    }

    #[test]
    fn test_should_not_inline_varargs() {
        let candidate = InlineCandidate {
            estimated_size: 5,
            has_inline_hint: true,
            is_recursive: false,
            defines_varargs_frame: true,
            consumes_va_list: true,
            has_computed_goto: false,
            saves_label_in_static: false,
            receives_nonlocal_goto: false,
            calls_returns_twice: false,
            is_interposable: false,
            call_count: 1,
            is_noinline: false,
            is_always_inline: false,
            forwards_caller_arguments: false,
            ..Default::default()
        };

        // Varargs functions should never inline
        assert!(!should_inline(
            &candidate,
            opt_at(2),
            CallerSize::unchanged(100),
            false
        ));
    }

    #[test]
    fn test_should_not_inline_recursive() {
        let candidate = InlineCandidate {
            estimated_size: 5,
            has_inline_hint: true,
            is_recursive: true,
            defines_varargs_frame: false,
            consumes_va_list: false,
            has_computed_goto: false,
            saves_label_in_static: false,
            receives_nonlocal_goto: false,
            calls_returns_twice: false,
            is_interposable: false,
            call_count: 1,
            is_noinline: false,
            is_always_inline: false,
            forwards_caller_arguments: false,
            ..Default::default()
        };

        // Recursive functions should not inline
        assert!(!should_inline(
            &candidate,
            opt_at(2),
            CallerSize::unchanged(100),
            false
        ));
    }

    #[test]
    fn test_should_not_inline_at_o0() {
        let candidate = InlineCandidate {
            estimated_size: 5,
            has_inline_hint: true,
            is_recursive: false,
            defines_varargs_frame: false,
            consumes_va_list: false,
            has_computed_goto: false,
            saves_label_in_static: false,
            receives_nonlocal_goto: false,
            calls_returns_twice: false,
            is_interposable: false,
            call_count: 1,
            is_noinline: false,
            is_always_inline: false,
            forwards_caller_arguments: false,
            ..Default::default()
        };

        // Should not inline at -O0
        assert!(!should_inline(
            &candidate,
            opt_at(0),
            CallerSize::unchanged(100),
            false
        ));
    }

    #[test]
    fn test_inline_hint_threshold() {
        let candidate = InlineCandidate {
            estimated_size: 30,
            has_inline_hint: true,
            is_recursive: false,
            defines_varargs_frame: false,
            consumes_va_list: false,
            has_computed_goto: false,
            saves_label_in_static: false,
            receives_nonlocal_goto: false,
            calls_returns_twice: false,
            is_interposable: false,
            call_count: 1,
            is_noinline: false,
            is_always_inline: false,
            forwards_caller_arguments: false,
            ..Default::default()
        };

        // 30 instructions with inline hint should inline
        assert!(should_inline(
            &candidate,
            opt_at(1),
            CallerSize::unchanged(100),
            false
        ));

        // Without hint, 30 instructions is too large
        let candidate_no_hint = InlineCandidate {
            has_inline_hint: false,
            ..candidate
        };
        assert!(!should_inline(
            &candidate_no_hint,
            opt_at(1),
            CallerSize::unchanged(100),
            false
        ));
    }

    /// c17's caps on the caller -- its stack in a recursive function, its
    /// size in any -- refuse neither an `always_inline` callee, which gcc
    /// always splices, nor a `__builtin_va_arg_pack` forwarder; both have
    /// calls nothing can stand in for (the kernel's FORTIFY helpers have no
    /// out-of-line copy, a static key's `"i"` operand is constant only once
    /// spliced). They still refuse an ordinary callee, and what makes a
    /// splice impossible still refuses all of them.
    #[test]
    fn test_always_inline_and_forwarders_ignore_the_caller_caps() {
        let forced = InlineCandidate {
            estimated_size: 4,
            is_always_inline: true,
            ..Default::default()
        };
        let forwarder = InlineCandidate {
            forwards_caller_arguments: true,
            ..forced.clone()
        };
        let plain = InlineCandidate {
            is_always_inline: false,
            ..forced.clone()
        };
        let huge = CallerSize::unchanged(HARD_CALLER_SIZE_CAP + 1);
        let recursive_large = CallerSize::unchanged(RECURSIVE_CALLER_MAX_STACK);
        for opt in [opt_at(0), opt_at(2)] {
            assert!(should_inline(&forced, opt, huge, false));
            assert!(should_inline(&forced, opt, recursive_large, true));
            assert!(should_inline(&forwarder, opt, huge, false));
            assert!(should_inline(&forwarder, opt, recursive_large, true));
            assert!(!should_inline(&plain, opt, huge, false));
            assert!(!should_inline(&plain, opt, recursive_large, true));
        }
        for impossible in [
            InlineCandidate {
                is_noinline: true,
                ..forwarder.clone()
            },
            InlineCandidate {
                is_recursive: true,
                ..forced.clone()
            },
            InlineCandidate {
                defines_varargs_frame: true,
                ..forced
            },
        ] {
            assert!(!should_inline(
                &impossible,
                opt_at(2),
                CallerSize::unchanged(10),
                false
            ));
        }
    }

    /// A function with the given name, `always_inline`, calling `callees`.
    fn forced_fn(types: &TypeTable, name: &str, callees: &[&str]) -> Function {
        let mut f = Function::new(name, types.int_id);
        f.is_static = true;
        f.is_inline = true;
        f.is_always_inline = true;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        for callee in callees {
            bb.add_insn(Instruction::call(
                None,
                callee,
                vec![],
                vec![],
                types.int_id,
                Bits::new(32),
            ));
        }
        bb.add_insn(Instruction::ret(None));
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        f
    }

    /// Only a cycle of `always_inline` calls makes its members recursive:
    /// `a` <-> `b` and `self_rec` are, `top` (which only reaches the cycle)
    /// and `leaf` are not, and a cycle through an ordinary function is not
    /// one, since only `always_inline` calls are spliced without limit.
    #[test]
    fn test_always_inline_cycles_are_found() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        module
            .functions
            .push(forced_fn(&types, "top", &["a", "leaf"]));
        module.functions.push(forced_fn(&types, "a", &["b"]));
        module
            .functions
            .push(forced_fn(&types, "b", &["a", "leaf"]));
        module
            .functions
            .push(forced_fn(&types, "self_rec", &["self_rec"]));
        module.functions.push(forced_fn(&types, "leaf", &[]));
        module
            .functions
            .push(forced_fn(&types, "via_plain", &["plain"]));
        module
            .functions
            .push(static_fn(&types, "plain", Some("via_plain")));
        let name = |i: usize| module.functions[i].name.as_str();
        let cycles: Vec<Vec<&str>> = always_inline_cycles(&module)
            .into_iter()
            .map(|c| c.into_iter().map(name).collect())
            .collect();
        assert_eq!(cycles, [vec!["a", "b"], vec!["self_rec"]]);
        let candidates = analyze_all_functions(&module);
        assert!(candidates["a"].is_recursive && candidates["b"].is_recursive);
        assert!(!candidates["top"].is_recursive && !candidates["via_plain"].is_recursive);
    }

    /// A chain of `always_inline` calls longer than the iterations that
    /// consider every call site is spliced all the way down, at -O0 too: gcc
    /// leaves no `always_inline` call standing.
    #[test]
    fn test_a_long_always_inline_chain_is_spliced_through() {
        let types = TypeTable::new(&Target::host());
        let names: Vec<String> = (0..MAX_INLINE_ITERATIONS * 3)
            .map(|i| format!("f{i}"))
            .collect();
        for level in [0, 2] {
            let mut module = Module::default();
            let mut main_func = forced_fn(&types, "main", &["f0"]);
            main_func.is_always_inline = false;
            main_func.is_static = false;
            module.functions.push(main_func);
            // Caller first: each round splices into `main` a callee that has
            // itself absorbed only one round's worth of the chain, so `main`
            // needs more rounds than `MAX_INLINE_ITERATIONS`.
            for (i, name) in names.iter().enumerate() {
                let callees: Vec<&str> = names.get(i + 1).map(String::as_str).into_iter().collect();
                module.functions.push(forced_fn(&types, name, &callees));
            }
            run(
                &mut module,
                &TypeTable::new(&crate::target::Target::host()),
                opt_at(level),
            );
            let main_func = module.functions.iter().find(|f| f.name == "main").unwrap();
            let calls: Vec<&str> = main_func
                .blocks
                .iter()
                .flat_map(|b| &b.insns)
                .filter_map(|i| i.local_callee())
                .collect();
            assert!(calls.is_empty(), "-O{level}: left {calls:?}");
        }
    }

    #[test]
    fn test_address_taken_function_not_removed() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();

        // Create a static function "handler" that would be removed if not address-taken
        let mut handler = Function::new("handler", types.int_id);
        handler.is_static = true;
        handler.is_inline = false;

        let mut handler_bb = BasicBlock::new(BasicBlockId(0));
        handler_bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret = Instruction::new(Opcode::Ret);
        ret.src = (vec![PseudoId(0)]).into();
        handler_bb.insns.push(ret);
        handler.add_block(handler_bb);
        handler.entry = BasicBlockId(0);
        handler.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(handler);

        // Create main function that takes the address of "handler"
        let mut main_func = Function::new("main", types.int_id);
        main_func.is_static = false;

        let mut main_bb = BasicBlock::new(BasicBlockId(0));
        main_bb.insns.push(Instruction::new(Opcode::Entry));

        // Create a symbol pseudo for "handler" function
        let handler_sym = Pseudo::sym(PseudoId(1), "handler".to_string());
        main_func.add_pseudo(handler_sym);

        // Create SymAddr instruction to take address of handler
        let sym_addr = Instruction::sym_addr(PseudoId(2), PseudoId(1), types.void_ptr_id);
        main_bb.insns.push(sym_addr);

        // Add a register pseudo for the result
        main_func.add_pseudo(Pseudo::reg(PseudoId(2), 2));

        let mut ret_main = Instruction::new(Opcode::Ret);
        ret_main.src = (vec![PseudoId(0)]).into();
        main_bb.insns.push(ret_main);
        main_func.add_block(main_bb);
        main_func.entry = BasicBlockId(0);
        main_func.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(main_func);

        // Verify both functions exist before
        assert_eq!(module.functions.len(), 2);
        assert!(module.functions.iter().any(|f| f.name == "handler"));
        assert!(module.functions.iter().any(|f| f.name == "main"));

        // Run remove_dead_functions
        remove_dead_functions(&mut module, false);

        // Handler should NOT be removed because its address is taken
        assert_eq!(module.functions.len(), 2);
        assert!(
            module.functions.iter().any(|f| f.name == "handler"),
            "handler function should be preserved because its address is taken"
        );
    }

    /// Build a static function `name` whose body calls `callee`, if given.
    fn static_fn(types: &TypeTable, name: &str, callee: Option<&str>) -> Function {
        let mut f = Function::new(name, types.int_id);
        f.is_static = true;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        if let Some(callee) = callee {
            bb.add_insn(Instruction::call(
                None,
                callee,
                vec![],
                vec![],
                types.int_id,
                Bits::new(32),
            ));
        }
        bb.add_insn(Instruction::ret(None));
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        f
    }

    /// A reference held only by a function that is itself dead is not a
    /// reference. One round of pruning leaves exactly that behind, and the
    /// surviving callee then reaches the linker with whatever undefined
    /// symbol its body named.
    #[test]
    fn test_dead_static_chain_is_pruned_to_a_fixpoint() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        // `foo` is called only by `bar`; `bar` is called by nobody.
        module.functions.push(static_fn(&types, "foo", None));
        module.functions.push(static_fn(&types, "bar", Some("foo")));
        module.functions.push(Function::new("main", types.int_id));

        remove_dead_functions(&mut module, false);

        assert!(
            !module.functions.iter().any(|f| f.name == "bar"),
            "an uncalled static must go"
        );
        assert!(
            !module.functions.iter().any(|f| f.name == "foo"),
            "and so must one whose only caller went with it"
        );
        assert!(module.functions.iter().any(|f| f.name == "main"));
    }

    /// Statics that call only one another are as dead as one nothing calls:
    /// counting each other's references kept a cycle alive at every level,
    /// where gcc emits neither. One that a live function calls stays, and
    /// keeps the other.
    #[test]
    fn test_dead_static_cycle_is_pruned() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        module.functions.push(static_fn(&types, "a", Some("b")));
        module.functions.push(static_fn(&types, "b", Some("a")));
        module.functions.push(static_fn(&types, "c", Some("d")));
        module.functions.push(static_fn(&types, "d", Some("c")));
        module.functions.push(static_fn(&types, "main", Some("c")));
        module.functions.last_mut().unwrap().is_static = false;

        remove_dead_functions(&mut module, false);

        let left: Vec<&str> = module.functions.iter().map(|f| f.name.as_str()).collect();
        assert_eq!(left, ["c", "d", "main"]);
    }

    /// `int f(int helper) { sink(&helper); }` takes the address of a
    /// parameter, not of the static function `helper`, so it keeps nothing
    /// alive -- through a `SymAddr` or an asm operand alike.
    #[test]
    fn test_object_spelled_like_a_static_does_not_keep_it() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        module.functions.push(static_fn(&types, "helper", None));
        let mut user = Function::new("main", types.int_id);
        user.add_pseudo(Pseudo::sym(PseudoId(1), "helper".to_string()));
        user.add_local("helper", PseudoId(1), types.int_id, None, None);
        user.next_pseudo = 3;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::sym_addr(
            PseudoId(2),
            PseudoId(1),
            types.int_id,
        ));
        bb.add_insn(Instruction::asm(AsmData {
            template: String::new(),
            outputs: Vec::new(),
            inputs: vec![AsmConstraint::new(
                PseudoId(1),
                "m",
                Target::host().arch,
                Bits::new(32),
            )],
            clobbers: Vec::new(),
            goto_labels: Vec::new(),
        }));
        bb.add_insn(Instruction::ret(None));
        user.add_block(bb);
        user.entry = BasicBlockId(0);
        module.functions.push(user);

        remove_dead_functions(&mut module, false);

        assert!(
            !module.functions.iter().any(|f| f.name == "helper"),
            "a local spelled like the static is not a reference to it"
        );
    }

    /// `__attribute__((used))` means exactly "keep this even though nothing
    /// refers to it".
    #[test]
    fn test_used_static_survives_the_prune() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        let mut kept = static_fn(&types, "kept", None);
        kept.symbol_attrs.used = true;
        module.functions.push(kept);
        module.functions.push(static_fn(&types, "dropped", None));
        module.functions.push(Function::new("main", types.int_id));

        remove_dead_functions(&mut module, false);

        assert!(module.functions.iter().any(|f| f.name == "kept"));
        assert!(!module.functions.iter().any(|f| f.name == "dropped"));
    }

    /// A static table naming the labels of a function that is removed goes
    /// with it, and so does a static that names the table: what is left
    /// would reference labels nothing defines, which the assembler rejects.
    /// A table of a surviving function, and an unrelated global, stay.
    #[test]
    fn test_label_tables_of_a_dead_function_go_with_it() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        let mut dead = static_fn(&types, "dead", None);
        dead.saves_label_in_static = true;
        let mut live = static_fn(&types, "live", None);
        live.saves_label_in_static = true;
        let mut main = static_fn(&types, "main", Some("live"));
        main.is_static = false;
        let label = |f: &str| BasicBlockId(0).label_symbol(f);
        let diff = |f: &str| Initializer::LabelDiff {
            end: label(f),
            start: label(f),
            addend: 4,
        };
        module.functions.extend([dead, live, main]);
        for (name, init) in [
            ("dead.d.0", diff("dead")),
            ("dead.t.1", Initializer::SymAddr(label("dead"))),
            ("dead.p.2", Initializer::SymAddr("dead.d.0".to_string())),
            ("live.d.0", diff("live")),
            ("other", Initializer::Int(1)),
        ] {
            module.add_global(name, types.int_id, init);
        }

        remove_dead_functions(&mut module, false);

        let names: Vec<&str> = module.globals.iter().map(|g| g.name.as_str()).collect();
        assert_eq!(names, ["live.d.0", "other"]);
    }

    /// `__attribute__((alias))` names its target in a `.set` the backend
    /// writes after this pass, so a static function exported only through an
    /// alias has no other reference -- and dropping it leaves `.set` naming
    /// nothing.
    #[test]
    fn test_alias_target_survives_the_prune() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        module.functions.push(static_fn(&types, "impl", None));
        module.functions.push(static_fn(&types, "dropped", None));
        module.functions.push(Function::new("main", types.int_id));
        module.aliases.push(crate::ir::SymbolAlias {
            name: "api".to_string(),
            target: "impl".to_string(),
            form: crate::parse::ast::AliasForm::Alias,
            is_static: false,
            weak: false,
            visibility: None,
        });

        remove_dead_functions(&mut module, false);

        assert!(module.functions.iter().any(|f| f.name == "impl"));
        assert!(!module.functions.iter().any(|f| f.name == "dropped"));
    }

    /// A `__builtin_X` call inside `X`'s own body reaches the library's `X`:
    /// not recursion, and not a call site to splice `X` into. Treating it as
    /// either rejected glibc's `always_inline` fortify wrappers outright.
    #[test]
    fn test_library_call_to_own_name_is_not_recursion() {
        let types = TypeTable::new(&Target::host());
        let mut wrapper = static_fn(&types, "strncpy", Some("strncpy"));
        let recursive = analyze_function(&wrapper, &HashMap::new());
        assert!(recursive.is_recursive, "a plain self-call is recursion");

        for insn in wrapper.blocks.iter_mut().flat_map(|b| b.insns.iter_mut()) {
            if insn.op == Opcode::Call {
                insn.extra_mut().callee_binding = crate::parse::ast::CalleeBinding::Library;
                assert_eq!(insn.local_callee(), None);
            }
        }
        let library = analyze_function(&wrapper, &HashMap::new());
        assert!(!library.is_recursive, "a library call is not recursion");

        let mut module = Module::default();
        module.functions.push(wrapper);
        assert_eq!(build_call_count_map(&module).get("strncpy"), None);
    }

    /// A name written into the assembly text is not a reference, as it is not
    /// to gcc: a static named only there goes unless it is `used`. Counting
    /// template words kept the kernel's unused `static inline void
    /// wbinvd(void)` wherever `asm("wbinvd")` appeared.
    #[test]
    fn test_asm_template_word_does_not_keep_a_static_alive() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        module.functions.push(static_fn(&types, "helper", None));
        let mut used = static_fn(&types, "used_helper", None);
        used.symbol_attrs.used = true;
        module.functions.push(used);

        let mut main_func = Function::new("main", types.int_id);
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(AsmData {
            template: "call helper; call used_helper".to_string(),
            outputs: Vec::new(),
            inputs: Vec::new(),
            clobbers: Vec::new(),
            goto_labels: Vec::new(),
        }));
        bb.add_insn(asm);
        bb.add_insn(Instruction::ret(None));
        main_func.add_block(bb);
        main_func.entry = BasicBlockId(0);
        module.functions.push(main_func);

        remove_dead_functions(&mut module, false);

        let names: Vec<&str> = module.functions.iter().map(|f| f.name.as_str()).collect();
        assert_eq!(names, ["used_helper", "main"]);
    }

    /// The block-scope statics of a removed function go with it, to a
    /// fixpoint through their initializers, at -O0 too; one an inlined copy
    /// still names, or one marked `used`, stays. Left behind, a static table
    /// in an unused header inline named objects nothing defines.
    #[test]
    fn test_statics_of_a_removed_function_go_with_it() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        let mut dead = static_fn(&types, "dead", None);
        dead.is_inline = true;
        dead.static_locals = vec![
            "dead.map.0".to_string(),
            "dead.outer.1".to_string(),
            "dead.kept.2".to_string(),
            "dead.shared.3".to_string(),
        ];
        module.functions.push(dead);
        module.add_global(
            "dead.map.0",
            types.int_id,
            Initializer::SymAddr("handler".to_string()),
        );
        module.add_global(
            "dead.outer.1",
            types.int_id,
            Initializer::SymAddr("dead.map.0".to_string()),
        );
        module.add_global("dead.kept.2", types.int_id, Initializer::Int(1));
        module.globals.last_mut().unwrap().symbol_attrs.used = true;
        module.add_global("dead.shared.3", types.int_id, Initializer::Int(2));
        // A file-scope static nothing names stays at -O0, as in gcc.
        module.add_global("file_static", types.int_id, Initializer::Int(3));
        module.globals.last_mut().unwrap().is_static = true;

        // `main` holds an inlined copy's reference to one of them.
        let mut main_func = Function::new("main", types.int_id);
        main_func.add_pseudo(Pseudo::sym(PseudoId(1), "dead.shared.3".to_string()));
        main_func.next_pseudo = 3;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::load(
            PseudoId(2),
            PseudoId(1),
            0,
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::ret(None));
        main_func.add_block(bb);
        main_func.entry = BasicBlockId(0);
        module.functions.push(main_func);

        remove_dead_functions(&mut module, true);

        let names: Vec<&str> = module.globals.iter().map(|g| g.name.as_str()).collect();
        assert_eq!(names, ["dead.kept.2", "dead.shared.3", "file_static"]);
    }

    /// Above -O0 every unreferenced static object goes, as gcc drops them,
    /// and with it a static function only its initializer named.
    #[test]
    fn test_unreferenced_static_objects_go_when_optimizing() {
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();
        module
            .functions
            .push(static_fn(&types, "only_in_table", None));
        module.add_global(
            "table",
            types.int_id,
            Initializer::SymAddr("only_in_table".to_string()),
        );
        module.globals.last_mut().unwrap().is_static = true;
        module.add_global("external", types.int_id, Initializer::Int(1));

        remove_dead_functions(&mut module, false);

        assert!(
            module.functions.is_empty(),
            "the table was its only reference"
        );
        let names: Vec<&str> = module.globals.iter().map(|g| g.name.as_str()).collect();
        assert_eq!(names, ["external"]);
    }

    /// A `weak` definition may be replaced at link time, so its body is not
    /// authoritative and must never be spliced into a caller.
    #[test]
    fn test_weak_definition_is_not_inlined() {
        let types = TypeTable::new(&Target::host());
        let mut weak = Function::new("impl", types.int_id);
        weak.symbol_attrs.weak = true;
        let candidate = analyze_function(&weak, &HashMap::new());
        assert!(candidate.is_interposable);
        assert!(
            !should_inline(&candidate, opt_at(2), CallerSize::unchanged(10), false),
            "an interposable definition must not be inlined"
        );

        // `static` cannot be interposed, whatever the attribute says.
        let mut weak_static = Function::new("impl", types.int_id);
        weak_static.symbol_attrs.weak = true;
        weak_static.is_static = true;
        assert!(!analyze_function(&weak_static, &HashMap::new()).is_interposable);
    }

    /// In a shared object an exported definition may be interposed at load
    /// time, so its body is not inlined, as gcc's `-fPIC` default: unless its
    /// visibility keeps it in the object, it is declared `inline`, or the
    /// unit was built `-fno-semantic-interposition`.
    #[test]
    fn test_exported_definition_in_shared_object_is_interposable() {
        let types = TypeTable::new(&Target::host());
        let exported = Function::new("exported", types.int_id);
        let mut hidden = Function::new("hidden", types.int_id);
        hidden.symbol_attrs.visibility = Some(crate::token::preprocess::SymbolVisibility::Hidden);
        let mut protected = Function::new("protected", types.int_id);
        protected.symbol_attrs.visibility =
            Some(crate::token::preprocess::SymbolVisibility::Protected);
        let mut inline = Function::new("inline", types.int_id);
        inline.is_inline = true;
        let mut local = Function::new("local", types.int_id);
        local.is_static = true;
        let mut weak = Function::new("weak", types.int_id);
        weak.symbol_attrs.weak = true;
        let mut module = Module {
            functions: vec![exported, hidden, protected, inline, local, weak],
            ..Default::default()
        };
        let interposable = |module: &Module| {
            let candidates = analyze_all_functions(module);
            let mut names: Vec<String> = candidates
                .into_iter()
                .filter(|(_, c)| c.is_interposable)
                .map(|(name, _)| name)
                .collect();
            names.sort();
            names
        };
        assert_eq!(interposable(&module), ["weak"]);
        module.exports_interposable = true;
        assert_eq!(interposable(&module), ["exported", "weak"]);
    }

    #[test]
    fn test_global_initializer_func_ref_preserved() {
        // Test that static functions referenced in global struct/array initializers
        // are NOT removed by dead function elimination.
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();

        // Create a static function "callback" with no direct callers
        let mut callback = Function::new("callback", types.int_id);
        callback.is_static = true;
        callback.is_inline = false;

        let mut callback_bb = BasicBlock::new(BasicBlockId(0));
        callback_bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret = Instruction::new(Opcode::Ret);
        ret.src = (vec![PseudoId(0)]).into();
        callback_bb.insns.push(ret);
        callback.add_block(callback_bb);
        callback.entry = BasicBlockId(0);
        callback.add_pseudo(Pseudo::val(PseudoId(0), 42));

        module.functions.push(callback);

        // Create main function (just returns 0)
        let mut main_func = Function::new("main", types.int_id);
        main_func.is_static = false;

        let mut main_bb = BasicBlock::new(BasicBlockId(0));
        main_bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret_main = Instruction::new(Opcode::Ret);
        ret_main.src = (vec![PseudoId(0)]).into();
        main_bb.insns.push(ret_main);
        main_func.add_block(main_bb);
        main_func.entry = BasicBlockId(0);
        main_func.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(main_func);

        // Add a global variable with a SymAddr initializer referencing "callback"
        // This simulates: static void (*handler)(void) = callback;
        module.globals.push(GlobalDef::new(
            "handler",
            types.void_ptr_id,
            Initializer::SymAddr("callback".to_string()),
        ));

        // Verify both functions exist before
        assert_eq!(module.functions.len(), 2);
        assert!(module.functions.iter().any(|f| f.name == "callback"));

        // Run remove_dead_functions
        remove_dead_functions(&mut module, false);

        // callback should NOT be removed because it's referenced in global initializer
        assert!(
            module.functions.iter().any(|f| f.name == "callback"),
            "callback function should be preserved because it's referenced in global initializer"
        );
    }

    #[test]
    fn test_global_struct_initializer_func_ref_preserved() {
        // Test function refs inside struct initializers in globals
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();

        // Create static function "my_handler"
        let mut handler = Function::new("my_handler", types.int_id);
        handler.is_static = true;

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret = Instruction::new(Opcode::Ret);
        ret.src = (vec![PseudoId(0)]).into();
        bb.insns.push(ret);
        handler.add_block(bb);
        handler.entry = BasicBlockId(0);
        handler.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(handler);

        // Create main
        let mut main_func = Function::new("main", types.int_id);
        let mut main_bb = BasicBlock::new(BasicBlockId(0));
        main_bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret_main = Instruction::new(Opcode::Ret);
        ret_main.src = (vec![PseudoId(0)]).into();
        main_bb.insns.push(ret_main);
        main_func.add_block(main_bb);
        main_func.entry = BasicBlockId(0);
        main_func.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(main_func);

        // Add global with struct initializer containing function reference
        // Simulates: struct { void (*fn)(void); } table = { my_handler };
        module.globals.push(GlobalDef::new(
            "table",
            types.void_ptr_id,
            Initializer::Struct {
                total_size: ByteSize::new(8),
                fields: vec![(
                    ByteSize::new(0),
                    ByteSize::new(8),
                    Initializer::SymAddr("my_handler".to_string()),
                )],
            },
        ));

        remove_dead_functions(&mut module, false);

        assert!(
            module.functions.iter().any(|f| f.name == "my_handler"),
            "my_handler should be preserved - referenced in global struct initializer"
        );
    }

    #[test]
    fn test_global_array_initializer_func_ref_preserved() {
        // Test function refs inside array initializers in globals
        let types = TypeTable::new(&Target::host());
        let mut module = Module::default();

        // Create static function "arr_func"
        let mut func = Function::new("arr_func", types.int_id);
        func.is_static = true;

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret = Instruction::new(Opcode::Ret);
        ret.src = (vec![PseudoId(0)]).into();
        bb.insns.push(ret);
        func.add_block(bb);
        func.entry = BasicBlockId(0);
        func.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(func);

        // Create main
        let mut main_func = Function::new("main", types.int_id);
        let mut main_bb = BasicBlock::new(BasicBlockId(0));
        main_bb.insns.push(Instruction::new(Opcode::Entry));
        let mut ret_main = Instruction::new(Opcode::Ret);
        ret_main.src = (vec![PseudoId(0)]).into();
        main_bb.insns.push(ret_main);
        main_func.add_block(main_bb);
        main_func.entry = BasicBlockId(0);
        main_func.add_pseudo(Pseudo::val(PseudoId(0), 0));

        module.functions.push(main_func);

        // Add global with array initializer containing function reference
        // Simulates: void (*handlers[])(void) = { arr_func };
        module.globals.push(GlobalDef::new(
            "handlers",
            types.void_ptr_id,
            Initializer::Array {
                elem_size: ByteSize::new(8),
                total_size: ByteSize::new(8),
                elements: vec![(
                    ByteSize::new(0),
                    Initializer::SymAddr("arr_func".to_string()),
                )],
            },
        ));

        remove_dead_functions(&mut module, false);

        assert!(
            module.functions.iter().any(|f| f.name == "arr_func"),
            "arr_func should be preserved - referenced in global array initializer"
        );
    }

    /// An `asm goto` label is a callee block ID and must be remapped.
    ///
    /// `clone_instruction` remaps `bb_true`/`bb_false` and the pseudos inside
    /// `asm_data.outputs`/`inputs`, but `goto_labels` holds `BasicBlockId`s
    /// too and was left alone. The label then named whichever *caller* block
    /// shared the id -- for a small callee, the block holding the asm itself,
    /// so the inlined branch jumped to its own address and hung.
    #[test]
    fn test_clone_instruction_remaps_asm_goto_labels() {
        let types = TypeTable::new(&Target::host());

        let mut callee = Function::new("callee", types.int_id);
        let mut cbb = BasicBlock::new(BasicBlockId(0));
        cbb.insns.push(Instruction::new(Opcode::Entry));
        cbb.insns.push(Instruction::ret(None));
        callee.add_block(cbb);
        // The block the label names.
        let mut target_bb = BasicBlock::new(BasicBlockId(1));
        target_bb.insns.push(Instruction::ret(None));
        callee.add_block(target_bb);
        callee.entry = BasicBlockId(0);

        // The caller needs blocks of its own, and specifically one at the
        // callee's id: that is the case the bug produced -- an unremapped
        // label silently naming a real, unrelated caller block.
        let mut caller = Function::new("caller", types.int_id);
        let mut caller_bb = BasicBlock::new(BasicBlockId(0));
        caller_bb.insns.push(Instruction::new(Opcode::Entry));
        caller_bb.insns.push(Instruction::ret(None));
        caller.add_block(caller_bb);
        for id in 1..4 {
            let mut b = BasicBlock::new(BasicBlockId(id));
            b.insns.push(Instruction::ret(None));
            caller.add_block(b);
        }
        caller.entry = BasicBlockId(0);
        caller.next_pseudo = 100;

        let mut ctx = InlineContext::new(
            &mut caller,
            &callee,
            vec![],
            ForwardedArgs::default(),
            None,
            0,
        );

        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(AsmData {
            template: "b %l[done]".to_string(),
            outputs: Vec::new(),
            inputs: Vec::new(),
            clobbers: Vec::new(),
            goto_labels: vec![(BasicBlockId(1), "done".to_string())],
        }));

        let cloned = clone_instruction(&mut ctx, &asm, &callee, &types);
        assert_eq!(cloned.len(), 1);
        let data = cloned[0]
            .extra()
            .asm_data
            .as_ref()
            .expect("asm_data should survive cloning");

        assert_eq!(data.goto_labels.len(), 1);
        let (bb, name) = &data.goto_labels[0];
        assert_eq!(name, "done", "the label's name is not remapped");
        // Asserted as agreement with the remapper, not as a literal id: what
        // matters is that the label follows the block wherever it was cloned to.
        assert_eq!(
            *bb,
            ctx.remap_bb(BasicBlockId(1)),
            "the goto label must name the *cloned* block"
        );
        assert_ne!(
            *bb,
            BasicBlockId(1),
            "leaving the callee's id names an unrelated caller block"
        );
    }

    /// A terminator, a phi and an `asm goto` come through inlining whole:
    /// width, type and position as they were, every pseudo and block -- the
    /// switch's cases and default, the phi's predecessors, the asm's labels
    /// -- in the caller's numbering.
    #[test]
    fn test_clone_instruction_keeps_width_position_and_labels() {
        let types = TypeTable::new(&Target::host());
        let mut callee = Function::new("callee", types.int_id);
        for id in 0..4 {
            let mut b = BasicBlock::new(BasicBlockId(id));
            b.insns.push(Instruction::ret(None));
            callee.add_block(b);
        }
        callee.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        callee.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        callee.entry = BasicBlockId(0);
        // Caller blocks at every callee id, so a label left in the callee's
        // numbering would name a real caller block.
        let mut caller = Function::new("caller", types.int_id);
        for id in 0..5 {
            caller.add_block(BasicBlock::new(BasicBlockId(id)));
        }
        caller.next_pseudo = 100;
        let mut ctx = InlineContext::new(
            &mut caller,
            &callee,
            vec![],
            ForwardedArgs::default(),
            None,
            0,
        );
        let pos = Some(crate::diag::Position {
            line: 42,
            col: 3,
            ..Default::default()
        });

        let mut sw = Instruction::switch_insn(
            PseudoId(0),
            vec![
                (0, 0, BasicBlockId(1)),
                (4294967296, 4294967296, BasicBlockId(2)),
            ],
            Some(BasicBlockId(3)),
            Bits::new(64),
        );
        sw.set_typ(Some(types.ulong_id));
        let cbr = Instruction::cbr(PseudoId(0), BasicBlockId(1), BasicBlockId(2));
        let mut phi = Instruction::phi(PseudoId(1), types.int_id, Bits::new(32));
        *phi.phi_list_mut() = vec![
            (BasicBlockId(1), PseudoId(0)),
            (BasicBlockId(2), PseudoId(0)),
        ];
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(AsmData {
            template: "jmp %l[out]".to_string(),
            outputs: Vec::new(),
            inputs: vec![crate::ir::AsmConstraint::new(
                PseudoId(0),
                "r",
                Target::host().arch,
                Bits::new(32),
            )],
            clobbers: Vec::new(),
            goto_labels: vec![(BasicBlockId(3), "out".to_string())],
        }));

        for mut insn in [sw, cbr, phi, asm] {
            insn.pos = pos;
            let cloned = clone_instruction(&mut ctx, &insn, &callee, &types);
            assert_eq!(cloned.len(), 1, "{:?}", insn.op);
            let new = &cloned[0];
            let mut expected = insn.clone();
            expected.for_each_pseudo_mut(|p| *p = ctx.pseudo_map[p]);
            expected.for_each_block_mut(|b| *b = ctx.bb_map[b]);
            assert_eq!(format!("{new:?}"), format!("{expected:?}"));
            assert_eq!(
                (new.op, new.size, new.typ(), new.pos),
                (insn.op, insn.size, insn.typ(), pos),
                "{:?} keeps its width, type and position",
                insn.op
            );
            assert!(
                new.control_targets()
                    .iter()
                    .chain(new.phi_list().iter().map(|(b, _)| b))
                    .all(|b| b.0 >= 5),
                "{:?} names only the cloned blocks: {new:?}",
                insn.op
            );
        }
    }

    /// `void *callee(void) { lab: return &&lab; }` -- the label's block is
    /// block 1, marked `addr_taken`, and its address a `Sym` spelled for it.
    fn label_address_callee(types: &TypeTable) -> Function {
        let mut callee = Function::new("callee", types.void_ptr_id);
        callee.is_static = true;
        callee.is_inline = true;
        callee.takes_label_addr = true;
        let mut entry = BasicBlock::new(BasicBlockId(0));
        entry.insns.push(Instruction::new(Opcode::Entry));
        entry.insns.push(Instruction::br(BasicBlockId(1)));
        entry.children = (vec![BasicBlockId(1)]).into();
        callee.add_block(entry);
        let mut lab = BasicBlock::new(BasicBlockId(1));
        lab.addr_taken = true;
        lab.parents = (vec![BasicBlockId(0)]).into();
        lab.insns.push(Instruction::sym_addr(
            PseudoId(1),
            PseudoId(0),
            types.void_ptr_id,
        ));
        lab.insns.push(Instruction::ret_typed(
            Some(PseudoId(1)),
            types.void_ptr_id,
            Bits::new(64),
        ));
        callee.add_block(lab);
        callee.entry = BasicBlockId(0);
        callee.add_pseudo(Pseudo::sym(
            PseudoId(0),
            BasicBlockId(1).label_symbol("callee"),
        ));
        callee.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        callee.next_pseudo = 2;
        callee
    }

    /// An implicit parameter copy moves exactly the object's bytes, in the
    /// 8/4/2/1 chunks `memexpand::block_chunks` gives every other block move.
    ///
    /// `while offset < size_bytes { load 64; store 64; offset += 8 }` rounds
    /// *up*: a 12-byte `struct P { float x, y, z; }` moved 16 bytes,
    /// over-reading the caller's argument and over-writing the callee's local.
    /// The fourth bytes are usually frame padding, so a program can be correct
    /// and still be reading memory that does not belong to the object -- and
    /// would fault if it ended a page.
    #[test]
    fn test_implicit_param_copy_moves_no_more_than_the_object() {
        let types = TypeTable::new(&Target::host());

        // `static void callee(struct P p)`, with the twelve bytes of `p`
        // arriving by address and copied into the callee's own local.
        let mut callee = Function::new("callee", types.void_id);
        callee.add_param("p", types.void_ptr_id);
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        bb.insns.push(Instruction::ret(None));
        callee.add_block(bb);
        callee.entry = BasicBlockId(0);
        callee.add_pseudo(Pseudo::sym(PseudoId(0), "p.0".to_string()));
        callee.next_pseudo = 1;
        callee
            .implicit_param_copies
            .push(crate::ir::ImplicitParamCopy {
                arg_index: 0,
                local_sym: PseudoId(0),
                size_bytes: ByteSize::new(12),
                qword_type: types.long_id,
                arg_is_address: true,
            });

        let mut caller = Function::new("caller", types.void_id);
        let mut cb = BasicBlock::new(BasicBlockId(0));
        cb.insns.push(Instruction::new(Opcode::Entry));
        cb.insns.push(Instruction::call(
            None,
            "callee",
            vec![PseudoId(0)],
            vec![types.void_ptr_id],
            types.void_id,
            Bits::new(0),
        ));
        cb.insns.push(Instruction::ret(None));
        caller.add_block(cb);
        caller.entry = BasicBlockId(0);
        caller.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        caller.next_pseudo = 1;

        assert!(inline_call_site(
            &mut caller,
            0,
            1,
            &callee,
            &TypeTable::new(&crate::target::Target::host()),
            &mut 0
        ));

        let moves: Vec<(Opcode, i64, u32)> = caller
            .blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .filter(|i| matches!(i.op, Opcode::Load | Opcode::Store))
            .map(|i| (i.op, i.offset(), i.size.get()))
            .collect();
        assert_eq!(
            moves,
            vec![
                (Opcode::Load, 0, 64),
                (Opcode::Store, 0, 64),
                (Opcode::Load, 8, 32),
                (Opcode::Store, 8, 32),
            ],
            "a 12-byte object has four bytes at offset 8, not eight"
        );
    }

    /// `static struct Q mk(void) { struct Q r; ...; return r; }`, whose `Ret`
    /// hands the aggregate back by *address* under `ret` -- the shape
    /// `emit_reg_aggregate_return` emits for a class no pair of general registers
    /// can carry.
    fn aggregate_address_ret_callee(
        types: &TypeTable,
        ret: crate::abi::ArgClass,
        size_bits: u32,
    ) -> Function {
        let mut callee = Function::new("mk", types.void_id);
        callee.is_static = true;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        // The address of the callee's own local, which is what the `Ret`
        // carries: `%1 = symaddr %0(@r)`.
        bb.insns.push(Instruction::sym_addr(
            PseudoId(1),
            PseudoId(0),
            types.long_id,
        ));
        let mut ret_insn =
            Instruction::ret_typed(Some(PseudoId(1)), types.long_id, Bits::new(size_bits));
        ret_insn.extra_mut().abi_info = Some(Box::new(crate::ir::CallAbiInfo::new(vec![], ret)));
        bb.insns.push(ret_insn);
        callee.add_block(bb);
        callee.entry = BasicBlockId(0);
        callee.add_pseudo(Pseudo::sym(PseudoId(0), "r.0".to_string()));
        callee.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        callee.next_pseudo = 2;
        callee
    }

    /// An inlined return of an aggregate handed back by address copies the
    /// aggregate's *bytes* into the call's result local, and phis nothing.
    ///
    /// A call leaves the value in that local and the caller reads it from
    /// there. Feeding the `Ret`'s source into the continuation phi instead
    /// gave the caller the address of the callee's own copy -- for
    /// `struct { __float128 a; }`, one SSE register and sixteen bytes, the
    /// post-opt IR read `%17 = phisrc.128 %16` where `%16` was a
    /// `symaddr.64`. The caller then stored a pointer into the first eight
    /// bytes of a sixteen-byte slot and read the other eight uninitialized,
    /// so inlining changed the answer.
    ///
    /// The bytes move in `memexpand::block_chunks`, so a width that is not a
    /// multiple of eight -- a three-`float` HFA is twelve bytes -- lands
    /// exactly rather than reaching past either object.
    #[test]
    fn test_inlined_aggregate_address_return_copies_the_value() {
        let types = TypeTable::new(&Target::host());
        let cases = [
            (
                "struct { __float128 a; }: one SSE register, sixteen bytes",
                crate::abi::ArgClass::Direct {
                    classes: vec![crate::abi::RegClass::Sse],
                    size_bits: crate::units::Bits::new(128),
                },
                128u32,
                vec![
                    (Opcode::Load, 0, 64),
                    (Opcode::Store, 0, 64),
                    (Opcode::Load, 8, 64),
                    (Opcode::Store, 8, 64),
                ],
            ),
            (
                "struct { float a, b, c; } as an HFA: twelve bytes",
                crate::abi::ArgClass::Hfa {
                    base: crate::abi::HfaBase::Float32,
                    count: 3,
                },
                96,
                vec![
                    (Opcode::Load, 0, 64),
                    (Opcode::Store, 0, 64),
                    (Opcode::Load, 8, 32),
                    (Opcode::Store, 8, 32),
                ],
            ),
        ];

        for (what, ret_class, size_bits, want) in cases {
            let callee = aggregate_address_ret_callee(&types, ret_class, size_bits);

            // `struct Q v = mk();` -- the result local the backend would have
            // written the returned registers into is the call's target.
            let mut caller = Function::new("caller", types.void_id);
            let mut cb = BasicBlock::new(BasicBlockId(0));
            cb.insns.push(Instruction::new(Opcode::Entry));
            cb.insns.push(Instruction::call(
                Some(PseudoId(0)),
                "mk",
                vec![],
                vec![],
                types.long_id,
                Bits::new(size_bits),
            ));
            cb.insns.push(Instruction::ret(None));
            caller.add_block(cb);
            caller.entry = BasicBlockId(0);
            caller.add_pseudo(Pseudo::sym(PseudoId(0), "__2reg_0".to_string()));
            caller.next_pseudo = 1;

            assert!(
                inline_call_site(
                    &mut caller,
                    0,
                    1,
                    &callee,
                    &TypeTable::new(&crate::target::Target::host()),
                    &mut 0
                ),
                "{what}"
            );

            let insns: Vec<&Instruction> =
                caller.blocks.iter().flat_map(|b| b.insns.iter()).collect();
            let moves: Vec<(Opcode, i64, u32)> = insns
                .iter()
                .filter(|i| matches!(i.op, Opcode::Load | Opcode::Store))
                .map(|i| (i.op, i.offset(), i.size.get()))
                .collect();
            assert_eq!(moves, want, "{what}");

            // Every store writes the result local, and nothing phis the
            // address: an address is not a value.
            for store in insns.iter().filter(|i| i.op == Opcode::Store) {
                assert_eq!(store.src.first(), Some(&PseudoId(0)), "{what}");
            }
            assert!(
                !insns
                    .iter()
                    .any(|i| matches!(i.op, Opcode::Phi | Opcode::PhiSource)),
                "{what}: the returned aggregate is not phi-ed"
            );
        }
    }

    /// Each inlined copy of a function that takes a label's address names
    /// its own clone of the block, in the caller.
    ///
    /// The label's `Sym` was treated like a global and kept its name, so every
    /// copy stored the address of the *callee's* block: gcc's 990208-1, where
    /// two callers must see different addresses, aborted -- and once the
    /// out-of-line body was dropped the symbol named nothing at all.
    #[test]
    fn test_inlined_label_address_names_the_callers_block() {
        let types = TypeTable::new(&Target::host());
        let callee = label_address_callee(&types);

        let candidate = analyze_function(&callee, &HashMap::new());
        assert!(
            !candidate.cannot_be_inlined(),
            "taking a label's address alone does not stop inlining"
        );

        let mut caller = Function::new("caller", types.void_ptr_id);
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        for target in [PseudoId(0), PseudoId(1)] {
            bb.insns.push(Instruction::call(
                Some(target),
                "callee",
                vec![],
                vec![],
                types.void_ptr_id,
                Bits::new(64),
            ));
        }
        bb.insns.push(Instruction::ret_typed(
            Some(PseudoId(1)),
            types.void_ptr_id,
            Bits::new(64),
        ));
        caller.add_block(bb);
        caller.entry = BasicBlockId(0);
        caller.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        caller.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        caller.next_pseudo = 2;

        // The first call, then the second -- now at the head of the first
        // copy's continuation block.
        assert!(inline_call_site(
            &mut caller,
            0,
            1,
            &callee,
            &TypeTable::new(&crate::target::Target::host()),
            &mut 0
        ));
        let (bb_idx, insn_idx) = caller
            .blocks
            .iter()
            .enumerate()
            .find_map(|(b, block)| {
                block
                    .insns
                    .iter()
                    .position(|i| i.op == Opcode::Call)
                    .map(|i| (b, i))
            })
            .expect("the second call is still there");
        assert!(inline_call_site(
            &mut caller,
            bb_idx,
            insn_idx,
            &callee,
            &TypeTable::new(&crate::target::Target::host()),
            &mut 0
        ));

        let labels: Vec<&str> = caller
            .pseudos
            .iter()
            .filter_map(|p| match &p.kind {
                PseudoKind::Sym(name) if name.starts_with(".L") => Some(name.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(labels.len(), 2, "one label symbol per copy: {labels:?}");
        assert_ne!(labels[0], labels[1], "the copies share an address");
        for name in &labels {
            let block = caller
                .blocks
                .iter()
                .find(|b| b.id.label_symbol("caller") == *name)
                .unwrap_or_else(|| panic!("{name} names no block of the caller"));
            assert!(block.addr_taken, "{name}'s block must survive DCE");
        }
        assert!(
            caller.takes_label_addr,
            "the caller now takes a label address, and memory analysis must know"
        );
    }

    /// What gcc refuses to copy, c17 refuses to inline: a computed `goto`,
    /// which may jump to an address an earlier call saved -- in another copy,
    /// a block of another function -- and a label address in a static
    /// initializer, which names the out-of-line body's blocks.
    #[test]
    fn test_computed_goto_and_static_label_table_are_not_inlined() {
        let types = TypeTable::new(&Target::host());

        let mut goto = label_address_callee(&types);
        let dispatch = goto.get_block_mut(BasicBlockId(0)).unwrap();
        dispatch.insns.pop();
        dispatch.insns.push(Instruction::indirect_br(PseudoId(1)));
        let candidate = analyze_function(&goto, &HashMap::new());
        assert!(candidate.has_computed_goto);
        assert!(candidate.cannot_be_inlined());

        let mut table = label_address_callee(&types);
        table.saves_label_in_static = true;
        assert!(analyze_function(&table, &HashMap::new()).cannot_be_inlined());
    }

    /// A function containing `__builtin_setjmp` receives a non-local goto,
    /// which gcc never copies ("can never be copied because it receives a
    /// non-local goto"): it stays a call even where it is small, static and
    /// called once -- and `always_inline` cannot override it.
    #[test]
    fn test_builtin_setjmp_receiver_is_not_inlined() {
        let src = r#"
void *buf[5];
extern void g(void);
static int recv(void) { if (__builtin_setjmp(buf)) return 1; g(); return 0; }
int caller(void) { return recv(); }
"#;
        let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
        let mut module = crate::ir::linearize::test_linearize::linearize_source(src, &target);
        let candidates = analyze_all_functions(&module);
        assert!(candidates["recv"].receives_nonlocal_goto);
        assert!(candidates["recv"].cannot_be_inlined());
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2),
        );
        assert_eq!(calls_left(&module, "caller", "recv"), 1, "recv was inlined");

        let mut forced = candidates["recv"].clone();
        forced.is_always_inline = true;
        assert!(!should_inline(
            &forced,
            opt_at(2),
            CallerSize {
                now: 10,
                original: 10
            },
            false
        ));
    }

    /// A function calling one that returns twice -- by gcc's list of names
    /// or by `__attribute__((returns_twice))` -- is never inlined ("can never
    /// be inlined because it uses setjmp"); one calling an ordinary function
    /// of a name close to them is.
    #[test]
    fn test_returns_twice_caller_is_not_inlined() {
        let src = r#"
extern int _setjmp(long *);
extern int rt(void *) __attribute__((returns_twice));
extern int setjmpx(long *);
long jb[64];
static int lib(void) { return _setjmp(jb); }
static int attr(void) { return rt(jb); }
static int plain(void) { return setjmpx(jb); }
int caller(void) { return lib() + attr() + plain(); }
"#;
        let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
        let mut module = crate::ir::linearize::test_linearize::linearize_source(src, &target);
        let candidates = analyze_all_functions(&module);
        for name in ["lib", "attr"] {
            assert!(candidates[name].calls_returns_twice, "{name}");
            assert!(candidates[name].cannot_be_inlined(), "{name}");
        }
        assert!(!candidates["plain"].calls_returns_twice);
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2),
        );
        assert_eq!(calls_left(&module, "caller", "lib"), 1, "lib was inlined");
        assert_eq!(calls_left(&module, "caller", "attr"), 1, "attr was inlined");
        assert_eq!(calls_left(&module, "caller", "plain"), 0, "plain was not");
    }

    #[test]
    fn test_clone_instruction_phisource() {
        // Test that clone_instruction correctly remaps PhiSource's target, src,
        // and phi_list (bb + pseudo back-pointer).
        let types = TypeTable::new(&Target::host());

        // Build a minimal callee function with a PhiSource instruction
        let mut callee = Function::new("callee", types.int_id);
        callee.add_pseudo(Pseudo::reg(PseudoId(0), 0)); // src
        callee.add_pseudo(Pseudo::reg(PseudoId(1), 1)); // phisource target
        callee.add_pseudo(Pseudo::phi(PseudoId(2), 0)); // phi target (back-pointer)

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        bb.insns.push(Instruction::ret(None));
        callee.add_block(bb);
        callee.entry = BasicBlockId(0);

        // Build a minimal caller
        let mut caller = Function::new("caller", types.int_id);
        caller.add_pseudo(Pseudo::val(PseudoId(0), 0));
        let mut caller_bb = BasicBlock::new(BasicBlockId(0));
        caller_bb.insns.push(Instruction::new(Opcode::Entry));
        caller_bb.insns.push(Instruction::ret(None));
        caller.add_block(caller_bb);
        caller.entry = BasicBlockId(0);
        caller.next_pseudo = 100;

        // Create InlineContext
        let mut ctx = InlineContext::new(
            &mut caller,
            &callee,
            vec![],                   // no call args
            ForwardedArgs::default(), // nothing forwarded
            None,                     // no return target
            0,
        );

        // Build a PhiSource instruction to clone:
        // %1 = phisrc %0, back-pointer → (bb5, %2)
        let mut phisrc =
            Instruction::phi_source(PseudoId(1), PseudoId(0), types.int_id, Bits::new(32));
        *phisrc.phi_list_mut() = vec![(BasicBlockId(5), PseudoId(2))];

        let cloned = clone_instruction(&mut ctx, &phisrc, &callee, &types);

        // Should produce exactly one instruction
        assert_eq!(cloned.len(), 1);
        let cloned_insn = &cloned[0];

        // Verify opcode preserved
        assert_eq!(cloned_insn.op, Opcode::PhiSource);

        // Verify target was remapped (should differ from original)
        let new_target = cloned_insn.target().expect("PhiSource should have target");
        assert_ne!(new_target, PseudoId(1), "target should be remapped");

        // Verify src was remapped
        assert_eq!(cloned_insn.src.len(), 1);
        let new_src = cloned_insn.src[0];
        assert_ne!(new_src, PseudoId(0), "src should be remapped");

        // Verify phi_list back-pointer was remapped (both bb and pseudo)
        assert_eq!(cloned_insn.phi_list().len(), 1);
        let (new_bb, new_pseudo) = cloned_insn.phi_source_dest().expect("a back-pointer");
        assert_ne!(new_bb, BasicBlockId(5), "phi_list bb should be remapped");
        assert_ne!(
            new_pseudo,
            PseudoId(2),
            "phi_list pseudo should be remapped"
        );

        // Verify type and size preserved
        assert_eq!(cloned_insn.typ(), Some(types.int_id));
        assert_eq!(cloned_insn.size, Bits::new(32));
    }

    /// A function of `adds` additions and a `ret`, and `calls` calls to
    /// `callee` if it has any -- sized exactly, as `function_size` counts.
    fn sized_func(name: &str, adds: u32, calls: usize, callee: &str) -> Function {
        let types = TypeTable::new(&Target::host());
        let int = types.int_id;
        let mut func = Function::new(name, int);
        func.is_static = true;
        func.add_pseudo(Pseudo::val(PseudoId(0), 1));
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.insns.push(Instruction::new(Opcode::Entry));
        for i in 1..=adds {
            func.add_pseudo(Pseudo::reg(PseudoId(i), i));
            bb.insns.push(Instruction::binop(
                Opcode::Add,
                PseudoId(i),
                PseudoId(0),
                PseudoId(0),
                int,
                Bits::new(32),
            ));
        }
        for _ in 0..calls {
            bb.insns.push(Instruction::call(
                None,
                callee,
                vec![],
                vec![],
                types.void_id,
                Bits::new(0),
            ));
        }
        bb.insns.push(Instruction::ret(Some(PseudoId(0))));
        func.add_block(bb);
        func.entry = BasicBlockId(0);
        func.next_pseudo = adds + 1;
        func
    }

    fn calls_left(module: &Module, caller: &str, callee: &str) -> usize {
        module
            .functions
            .iter()
            .find(|f| f.name == caller)
            .unwrap()
            .blocks
            .iter()
            .flat_map(|b| &b.insns)
            .filter(|i| i.local_callee() == Some(callee))
            .count()
    }

    /// The growth limit binds across the call sites of one caller, and across
    /// the pass's iterations.
    ///
    /// Every decision for a caller was made against its size before any
    /// splice -- the refresh after splicing came too late for any of them to
    /// see -- so thirty calls to a ten-instruction leaf all passed a limit
    /// that has room for twenty-six. And the limit was proportional to the
    /// caller's *current* size, so each iteration of the pass granted the
    /// whole allowance again.
    #[test]
    fn test_growth_limit_counts_every_accepted_call_site() {
        // Caller: 484 additions, 36 calls, one ret = 521. Leaf: 9 additions
        // and a ret = 10 (0 params, call_cost = 2, net_growth = 8). The limit
        // is 521 * 1.5 = 781, which 521 + 32 * 8 = 777 meets and
        // 521 + 33 * 8 = 785 does not, leaving 4 calls un-inlined.
        let mut module = Module::default();
        let mut big = sized_func("big", 484, 36, "leaf");
        big.is_static = false; // externally visible, so it survives the pass
        module.functions.push(big);
        module.functions.push(sized_func("leaf", 9, 0, ""));
        assert_eq!(function_size(&module.functions[0]), 521);
        assert_eq!(function_size(&module.functions[1]), 10);
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2),
        );
        assert_eq!(calls_left(&module, "big", "leaf"), 4);
    }

    /// `flatten`: every call site of the caller is spliced past every cap,
    /// and so are the calls the spliced bodies bring in -- but not at -O0,
    /// and not a call into a cycle, nor a `noipa` callee.
    #[test]
    fn test_flatten_splices_the_whole_call_tree() {
        let build = || {
            let mut module = Module::default();
            let mut big = sized_func("big", 490, 30, "mid");
            big.is_static = false;
            big.is_flatten = true;
            module.functions.push(big);
            // `mid` is far over every size cap, and calls `leaf` twice.
            module.functions.push(sized_func("mid", 300, 2, "leaf"));
            module.functions.push(sized_func("leaf", 9, 1, "ping"));
            // Too large for anything but `flatten` to splice.
            module.functions.push(sized_func("ping", 300, 1, "pong"));
            module.functions.push(sized_func("pong", 300, 1, "ping"));
            module
        };
        let mut module = build();
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2),
        );
        assert_eq!(calls_left(&module, "big", "mid"), 0);
        assert_eq!(calls_left(&module, "big", "leaf"), 0);
        assert_eq!(calls_left(&module, "big", "ping"), 60);
        let mut module = build();
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(0),
        );
        assert_eq!(calls_left(&module, "big", "mid"), 30);
        let mut module = build();
        module.functions[1].is_noipa = true;
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2),
        );
        assert_eq!(calls_left(&module, "big", "mid"), 30);
    }

    /// A `target("sse4.1")` body is never spliced into a baseline function,
    /// where its SSE4.1 instructions would run on any CPU; a baseline body is
    /// spliced into an SSE4.1 function, where it is valid. gcc 13 decides
    /// both the same way.
    #[test]
    fn test_inlining_respects_the_target_isa() {
        let src = r#"
static int base(int x) { return x * 3 + 1; }
__attribute__((target("sse4.1"))) static int hi(int x) { return x * 5 + 2; }
__attribute__((target("sse4.1"))) int callhi(int x) { return base(x); }
int callbase(int x) { return hi(x); }
__attribute__((target("sse4.1"))) int callsame(int x) { return hi(x); }
"#;
        let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
        let mut module = crate::ir::linearize::test_linearize::linearize_source(src, &target);
        run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2),
        );
        assert_eq!(
            calls_left(&module, "callbase", "hi"),
            1,
            "SSE4.1 into baseline"
        );
        assert_eq!(
            calls_left(&module, "callhi", "base"),
            0,
            "baseline into SSE4.1"
        );
        assert_eq!(calls_left(&module, "callsame", "hi"), 0, "same ISA");
    }

    /// The edges of a spliced body are the ones its instructions name, and
    /// the call block's successors move to the continuation: after inlining
    /// a callee with a loop and three returns into a caller whose code after
    /// the call branches and joins at a phi, the whole function validates
    /// (I8: `children` is what each block's instructions name and `parents`
    /// its inverse; I9: every phi takes one operand per predecessor).
    #[test]
    fn test_inlined_body_edges_agree_with_its_instructions() {
        let src = r#"
static int pick(int n, int a, int b) {
    int s = 0;
    for (int i = 0; i < n; i++) {
        s += i;
        if (s > a)
            return s;
    }
    if (b)
        return b;
    return -s;
}
int caller(int n, int a, int b) {
    int r = pick(n, a, b);
    if (r > 0)
        r = r * 2;
    return r + 1;
}
"#;
        let mut module =
            crate::ir::linearize::test_linearize::linearize_source(src, &Target::host());
        assert!(run(
            &mut module,
            &TypeTable::new(&crate::target::Target::host()),
            opt_at(2)
        ));
        let caller = module
            .functions
            .iter()
            .find(|f| f.name == "caller")
            .expect("caller survives");
        assert!(
            !caller
                .blocks
                .iter()
                .flat_map(|b| &b.insns)
                .any(|i| i.local_callee() == Some("pick")),
            "the call was inlined"
        );
        if let Err(e) = crate::ir::validate::validate_function(caller) {
            panic!("invalid after inlining: {e:?}\n{caller:?}");
        }
        let cont = caller
            .blocks
            .iter()
            .find(|b| b.label.as_deref().is_some_and(|l| l.ends_with("_cont")))
            .expect("a continuation block");
        assert_eq!(cont.parents.len(), 3, "one edge per return");
        let phi = cont
            .insns
            .iter()
            .find(|i| i.op == Opcode::Phi)
            .expect("the return value joins at a phi");
        let mut along: Vec<_> = phi.phi_list().iter().map(|(b, _)| *b).collect();
        let mut preds = cont.parents.clone();
        along.sort();
        preds.sort();
        assert_eq!(along.as_slice(), preds.as_slice());
    }

    /// Bottom-up inlining with fresh post-inline callee sizes prevents
    /// exponential code blowup on a 14-level doubling call chain.
    #[test]
    fn bottom_up_inlining_caps_doubling_call_chain() {
        let src = "int leaf(int);\n\
                   static int f0(int x) { return leaf(x) + 1; }\n\
                   static int f1(int x) { return f0(x) + f0(x + 1); }\n\
                   static int f2(int x) { return f1(x) + f1(x + 1); }\n\
                   static int f3(int x) { return f2(x) + f2(x + 1); }\n\
                   static int f4(int x) { return f3(x) + f3(x + 1); }\n\
                   static int f5(int x) { return f4(x) + f4(x + 1); }\n\
                   static int f6(int x) { return f5(x) + f5(x + 1); }\n\
                   static int f7(int x) { return f6(x) + f6(x + 1); }\n\
                   static int f8(int x) { return f7(x) + f7(x + 1); }\n\
                   static int f9(int x) { return f8(x) + f8(x + 1); }\n\
                   static int f10(int x) { return f9(x) + f9(x + 1); }\n\
                   static int f11(int x) { return f10(x) + f10(x + 1); }\n\
                   static int f12(int x) { return f11(x) + f11(x + 1); }\n\
                   static int f13(int x) { return f12(x) + f12(x + 1); }\n\
                   int top(int x) { return f13(x); }\n";
        let target = crate::target::Target::host();
        let (mut module, types) =
            crate::ir::linearize::test_linearize::linearize_source_with_types(src, &target);
        run(&mut module, &types, opt_at(2));
        let total_insns: usize = module.functions.iter().map(function_size).sum();
        assert!(
            total_insns < 2000,
            "exponential inlining blowup: {total_insns} total instructions"
        );
    }

    /// Inlined local variable names live outside the C identifier namespace so
    /// a user local named `sq_inline0_t` never collides with an inlined copy
    /// of `sq`'s local `t`.
    #[test]
    fn inlined_local_names_never_collide_with_user_identifiers() {
        let src = "static inline __attribute__((always_inline)) int sq(int x) {\n\
                       int t[2] = { x, x + 1 };\n\
                       return t[0] + t[1];\n\
                   }\n\
                   int fa(int x) {\n\
                       int sq_inline0_t[4] = { x, 1, 2, 3 };\n\
                       return sq_inline0_t[0] + sq(x);\n\
                   }\n";
        let target = crate::target::Target::host();
        let (mut module, types) =
            crate::ir::linearize::test_linearize::linearize_source_with_types(src, &target);
        run(&mut module, &types, opt_at(0));
        let fa = module.functions.iter().find(|f| f.name == "fa").unwrap();
        assert!(
            fa.locals.keys().any(|k| k.starts_with("sq_inline0_t.")),
            "caller's local sq_inline0_t was overwritten: {:?}",
            fa.locals.keys().collect::<Vec<_>>()
        );
        assert!(
            fa.locals.keys().any(|k| k.starts_with(".inl.sq.")),
            "inlined local should use dot-prefixed namespace: {:?}",
            fa.locals.keys().collect::<Vec<_>>()
        );
    }

    /// An `always_inline` `_Complex`-returning function must inline cleanly
    /// into its caller's `__cret` slot.
    #[test]
    fn always_inline_complex_return_inlines_cleanly() {
        let src = "extern inline __attribute__((always_inline, gnu_inline))\n\
                   double _Complex cf(double a) { return a + 2.0 * __extension__ 1.0i; }\n\
                   double use_cf(double x) { double _Complex z = cf(x); return __real__ z + __imag__ z; }\n";
        let target = crate::target::Target::host();
        let (mut module, types) =
            crate::ir::linearize::test_linearize::linearize_source_with_types(src, &target);
        assert!(run(&mut module, &types, opt_at(0)));
        let f = module
            .functions
            .iter()
            .find(|f| f.name == "use_cf")
            .unwrap();
        assert!(
            !f.blocks
                .iter()
                .flat_map(|b| &b.insns)
                .any(|i| i.local_callee() == Some("cf")),
            "always_inline _Complex function `cf` was not inlined"
        );
        crate::ir::validate::validate_function(f).unwrap();
    }

    /// Tiny frame-free accessors (e.g. `return p->tok;` and `p->pos++`) must
    /// still inline into recursive and very large callers instead of being
    /// blocked by instruction-count caps.
    #[test]
    fn tiny_frame_free_accessors_inline_into_recursive_and_large_callers() {
        let accessor = InlineCandidate {
            estimated_size: 4,
            param_count: 1,
            adds_frame_space: false,
            has_inline_hint: true,
            call_count: 50,
            ..Default::default()
        };
        let huge = CallerSize::unchanged(HARD_CALLER_SIZE_CAP + 1);
        let recursive_large = CallerSize::unchanged(RECURSIVE_CALLER_MAX_STACK);
        assert!(should_inline(&accessor, opt_at(2), huge, false));
        assert!(should_inline(&accessor, opt_at(2), recursive_large, true));
        // Still never inline at -O0 without always_inline.
        assert!(!should_inline(&accessor, opt_at(0), huge, false));
        // If it adds stack locals, caps still apply.
        let with_locals = InlineCandidate {
            adds_frame_space: true,
            ..accessor
        };
        assert!(!should_inline(&with_locals, opt_at(2), huge, false));
        assert!(!should_inline(
            &with_locals,
            opt_at(2),
            recursive_large,
            true
        ));
    }

    /// Iterative Tarjan SCC handles deep call chains without recursing on the
    /// host stack and yields callees before callers.
    #[test]
    fn iterative_tarjan_sccs_handles_deep_chain_and_cycles() {
        let depth = 10_000usize;
        let mut edges = vec![Vec::new(); depth];
        for (i, slot) in edges.iter_mut().enumerate().take(depth - 1) {
            slot.push(i + 1);
        }
        let sccs = tarjan_sccs(depth, &edges);
        assert_eq!(sccs.len(), depth);
        // Sink (depth - 1) comes first, root (0) comes last.
        assert_eq!(sccs[0], vec![depth - 1]);
        assert_eq!(sccs[depth - 1], vec![0]);

        // Cycle 0 <-> 1 calling leaf 2.
        let cyc_edges = vec![vec![1, 2], vec![0], vec![]];
        let mut cyc_sccs = tarjan_sccs(3, &cyc_edges);
        for c in &mut cyc_sccs {
            c.sort_unstable();
        }
        assert_eq!(cyc_sccs, vec![vec![2], vec![0, 1]]);
    }
}
