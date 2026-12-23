//! Static call-site inventory of a pure-call table.
//!
//! The number of `Call` operations an owner's body issues for one callee,
//! counted through every nested region, is a construction fact of the checked
//! program (SPEC_0040 SOLVE-C73): a callee evaluated once per authored
//! occurrence has one site per occurrence. Executors that run every site (the
//! Cranelift and WASM adapters) evaluate it once per executed site, so this
//! count is the cost owner a report can pin without running the program.
//!
//! The same walk finds the short owners called inside a loop, which a
//! printer places at their call sites (`loop_callees`).

use super::{SolvePureCallOwnerId, SolvePureCallTable};
use crate::typed_program::{SolveOperation, TypedProgram};
use rumoca_core::Span;

/// The `Call` operations one caller owner's body issues for one callee.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SolveCallSiteCount {
    pub caller: SolvePureCallOwnerId,
    pub callee: SolvePureCallOwnerId,
    /// Source span of the callee's call occurrence.
    pub callee_provenance: Span,
    /// Static `Call` operations in the caller's body, regions included.
    pub sites: u32,
}

impl SolvePureCallTable {
    /// Every (caller, callee) pair with at least one call site, in caller
    /// then callee order.
    #[must_use]
    pub fn call_site_counts(&self) -> Vec<SolveCallSiteCount> {
        let mut counts = Vec::new();
        for caller in self.owners() {
            let mut sites = std::collections::BTreeMap::new();
            count_sites(caller.body(), &mut sites);
            counts.extend(sites.into_iter().filter_map(|(callee, sites)| {
                let callee = self.owners().get(callee as usize)?;
                Some(SolveCallSiteCount {
                    caller: caller.id(),
                    callee: callee.id(),
                    callee_provenance: callee.provenance(),
                    sites,
                })
            }));
        }
        counts
    }
}

/// The most operations, counted through every nested region, of an owner the
/// printer places at each of its call sites: placement copies the body once
/// per site, so only a short body is placed. This bound places the per-row
/// contact assembly of the MicroDuck benchmark (its longest owner here has 251
/// operations) and grows its compiled functions by about 5%.
pub(super) const LOOP_CALLEE_OPERATIONS: usize = 256;

/// Where one owner is called and what its body holds, for a printer that
/// places short bodies at their call sites instead of calling them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SolveLoopCallee {
    /// At least one call site is inside a fold or map region of a caller, or
    /// in the body of an owner placed in such a loop, so the call repeats on
    /// every pass of that loop.
    pub called_in_loop: bool,
    /// The body holds at most [`LOOP_CALLEE_OPERATIONS`] operations through
    /// every nested region, so placing it at each call copies little.
    pub short_body: bool,
}

impl SolveLoopCallee {
    /// The body itself is placed at each call site. Placement keeps every
    /// operation and its order, so the result is unchanged; only the call,
    /// its argument arrays and its frame go.
    #[must_use]
    pub const fn placed_at_calls(self) -> bool {
        self.called_in_loop && self.short_body
    }
}

impl SolvePureCallTable {
    /// Per owner, in owner order: where it is called and what its body holds
    /// ([`SolveLoopCallee`]). A member of a recursive group (SOLVE-C62) is
    /// never placed: both facts are false for it.
    #[must_use]
    pub fn loop_callees(&self) -> Vec<SolveLoopCallee> {
        let owners = self.owners();
        let recursive: Vec<bool> = owners
            .iter()
            .map(|owner| self.recursive_group(owner.id()).is_some())
            .collect();
        let mut callees: Vec<SolveLoopCallee> = owners
            .iter()
            .zip(&recursive)
            .map(|(owner, &recursive)| SolveLoopCallee {
                called_in_loop: false,
                short_body: !recursive && short_body(owner.body()),
            })
            .collect();
        let calls: Vec<Vec<(usize, bool)>> = owners
            .iter()
            .map(|owner| loop_call_sites(owner.body()))
            .collect();
        // A call inside a fold or map repeats, and so does every call in the
        // body of an owner placed in that loop. A pass only sets facts, so the
        // marking ends.
        while calls
            .iter()
            .enumerate()
            .fold(false, |changed, (caller, sites)| {
                let placed = callees[caller].placed_at_calls();
                mark_repeated_calls(&mut callees, sites, placed, &recursive) || changed
            })
        {}
        callees
    }
}

/// Mark the owners `sites` call repeatedly (each call inside a loop, or
/// every call when the caller is `placed` in one) as called in a loop.
/// Whether a fact changed.
fn mark_repeated_calls(
    callees: &mut [SolveLoopCallee],
    sites: &[(usize, bool)],
    placed: bool,
    recursive: &[bool],
) -> bool {
    let mut changed = false;
    for &(called, in_loop) in sites {
        let repeats = (in_loop || placed) && !recursive.get(called).copied().unwrap_or(true);
        if let Some(fact) = callees
            .get_mut(called)
            .filter(|fact| repeats && !fact.called_in_loop)
        {
            fact.called_in_loop = true;
            changed = true;
        }
    }
    changed
}

/// At most [`LOOP_CALLEE_OPERATIONS`] operations through every nested
/// region, a fold or map counting once with each operation of its body.
fn short_body(body: &TypedProgram) -> bool {
    let mut operations = 0usize;
    visit_operations(body, false, &mut |_, _| operations += 1);
    operations <= LOOP_CALLEE_OPERATIONS
}

/// Every `Call` of `body`: the callee's owner index, and whether the call is
/// inside a fold or map region.
fn loop_call_sites(body: &TypedProgram) -> Vec<(usize, bool)> {
    let mut sites = Vec::new();
    visit_operations(body, false, &mut |operation, in_loop| {
        if let SolveOperation::Call { owner, .. } = operation {
            sites.push((owner.index() as usize, in_loop));
        }
    });
    sites
}

fn count_sites(program: &TypedProgram, sites: &mut std::collections::BTreeMap<u32, u32>) {
    visit_operations(program, false, &mut |operation, _| {
        if let SolveOperation::Call { owner, .. } = operation {
            *sites.entry(owner.index()).or_default() += 1;
        }
    });
}

/// Visit every operation of `program`, nested regions included, with whether
/// it runs inside a fold or map region (`in_loop`).
fn visit_operations(
    program: &TypedProgram,
    in_loop: bool,
    visit: &mut impl FnMut(&SolveOperation, bool),
) {
    for spanned in program.operations() {
        let operation = spanned.operation();
        visit(operation, in_loop);
        match operation {
            SolveOperation::AssignedConditional { program } => {
                visit_operations(program.if_true().body(), in_loop, visit);
                visit_operations(program.if_false().body(), in_loop, visit);
            }
            SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => {
                for region in crate::conditional_regions(if_true, else_ifs, otherwise) {
                    visit_operations(region.body(), in_loop, visit);
                }
            }
            SolveOperation::Map { body, .. } => visit_operations(body.body(), true, visit),
            SolveOperation::Fold {
                transition,
                continuation,
                ..
            } => {
                visit_operations(transition.body(), true, visit);
                if let Some(continuation) = continuation {
                    visit_operations(continuation.body(), true, visit);
                }
            }
            _ => {}
        }
    }
}
