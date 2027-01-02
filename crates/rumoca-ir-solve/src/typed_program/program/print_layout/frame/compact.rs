//! Root-only storage reductions. Slots belong to this program, regions take
//! explicit captures and own their own slots. Never discard a computation
//! with effects, a boundary store or a value that may be observed on a fault.

use serde::Serialize;

use super::super::super::{SolveOperation, SolveStorageClass, TypedProgram};
use crate::SolveScalarType;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct Compact {
    // Indexed by root slot and register, respectively.
    pub(super) root_program: usize,
    pub(super) discard: Vec<bool>,
    pub(super) uniform: Vec<Option<usize>>,
    pub(super) intervals: Vec<Interval>,
    pub(super) handoff: Vec<Option<usize>>,
    pub(super) result: Vec<Option<usize>>,
}

/// Closed intervals in the frame walk. A child program uses its own register
/// namespace. The program index is the postorder index in the issued layout.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct Interval {
    pub(super) program: usize,
    pub(super) register: usize,
    pub(super) first: usize,
    pub(super) last: usize,
    pub(super) pool: usize,
    pub(super) elements: u32,
    pub(super) scalar: SolveScalarType,
}

impl Compact {
    pub(super) fn of(program: &TypedProgram) -> Result<Self, String> {
        let layout = program.print_layout()?;
        let storage = &layout.storage_layout;
        let mut discard: Vec<_> = program
            .slots()
            .iter()
            .map(|slot| {
                slot.storage() == SolveStorageClass::MethodLocal
                    && slot.value_type().scalar_count() > 1
                    && matches!(
                        slot.value_type().element_type(),
                        SolveScalarType::Real { .. }
                    )
            })
            .collect();
        let mut constant = vec![false; program.register_types().len()];
        let mut uniform = vec![None; constant.len()];
        for issued in program.operations() {
            match *issued.operation() {
                SolveOperation::Load { slot, .. } => discard[slot.index()] = false,
                SolveOperation::Constant { destination, .. } => {
                    let id = destination.index();
                    constant[id] = program.register_types()[id].dimensions().is_empty()
                        && storage.inline_of()[id].is_none()
                        && storage.forward_to()[id].is_none();
                }
                SolveOperation::Fill { destination, value } if constant[value.index()] => {
                    let ty = &program.register_types()[destination.index()];
                    uniform[destination.index()] = (ty.scalar_count() > 1
                        && matches!(ty.element_type(), SolveScalarType::Real { .. }))
                    .then_some(value.index());
                }
                _ => {}
            }
        }
        // A forwarded definition writes the slot directly. Keep the slot
        // unless that definition is itself a dispensable literal fill.
        // Forwarding proves a single use, the slot's same-type Store.
        for (register, target) in storage.forward_to().iter().enumerate() {
            if let Some(slot) = target
                && uniform[register].is_none()
            {
                discard[*slot] = false;
            }
        }
        let mut plan = Self {
            root_program: 0,
            discard,
            uniform,
            intervals: Vec::new(),
            handoff: vec![None; constant.len()],
            result: vec![None; constant.len()],
        };
        plan.keep_observed_arrays(program);
        plan.join_fold_seeds(program);
        Ok(plan)
    }

    /// A scalar literal lives in an immutable root local. A fold copies it
    /// into every element of its own checked, shape-matched carry before the
    /// first iteration (also for empty domains). No capture, projection,
    /// update or other use can observe the original fill.
    fn keep_observed_arrays(&mut self, program: &TypedProgram) {
        for issued in program.operations() {
            let op = issued.operation();
            if matches!(op, SolveOperation::Store { slot, .. } if self.discard[slot.index()]) {
                continue;
            }
            op.visit_input_registers(|register| {
                let seed_only = matches!(op, SolveOperation::Fold { initial, captures, .. }
                    if initial.contains(&register) && !captures.contains(&register));
                let id = register.index();
                self.uniform[id] = self.uniform[id].filter(|_| seed_only);
            });
        }
    }
}

impl Compact {
    /// After a fold has initialized its entire result, the next fold may
    /// adopt it. Require one use (apart from omitted stores), as exactly
    /// one initial, never a capture or update. Thus there is no alias of
    /// the old value. Keep disjoint pairs to avoid any transitive renaming.
    fn join_fold_seeds(&mut self, program: &TypedProgram) {
        let mut uses = vec![0usize; self.uniform.len()];
        let mut carries = vec![false; uses.len()];
        for issued in program.operations() {
            let op = issued.operation();
            if !matches!(op, SolveOperation::Store { slot, .. } if self.discard[slot.index()]) {
                op.visit_input_registers(|r| uses[r.index()] += 1);
            }
        }
        for issued in program.operations() {
            let SolveOperation::Fold {
                initial,
                destinations,
                captures,
                ..
            } = issued.operation()
            else {
                continue;
            };
            for (source, dest) in initial.iter().zip(destinations) {
                let (s, d) = (source.index(), dest.index());
                let transferable = carries[s]
                    && uses[s] == 1
                    && self.handoff[s].is_none()
                    && !captures.contains(source)
                    && initial.iter().filter(|r| *r == source).count() == 1
                    && program.register_types()[s] == program.register_types()[d];
                self.handoff[d] = transferable.then_some(s);
                let ty = &program.register_types()[d];
                carries[d] = ty.scalar_count() > 1
                    && matches!(ty.element_type(), SolveScalarType::Real { .. });
            }
        }
    }

    /// Only inside private functions invoked with fresh caller destinations.
    /// A fault abandons that private result. The caller consumes only status
    /// bits on that edge. Block slots, including rollback buffers, are never
    /// function result storage.
    pub(super) fn place_result(&mut self, program: &TypedProgram) {
        let Some(last) = program
            .operations()
            .iter()
            .rev()
            .find(|op| !matches!(op.operation(), SolveOperation::Store { .. }))
        else {
            return;
        };
        let (SolveOperation::Call { destinations, .. } | SolveOperation::Fold { destinations, .. }) =
            last.operation()
        else {
            return;
        };
        for issued in program.operations() {
            let SolveOperation::Store { source, slot } = issued.operation() else {
                continue;
            };
            let id = source.index();
            let out = &program.slots()[slot.index()];
            if out.storage() == SolveStorageClass::Output
                && out.value_type().scalar_count() > 1
                && matches!(
                    out.value_type().element_type(),
                    SolveScalarType::Real { .. }
                )
                && out.value_type() == &program.register_types()[id]
                && destinations.contains(source)
                && self.handoff[id].is_none()
                && self.single_return(program, slot.index(), id)
            {
                self.result[id] = Some(slot.index());
            }
        }
    }

    fn single_return(&self, program: &TypedProgram, slot: usize, source: usize) -> bool {
        let mut stores = 0;
        for issued in program.operations() {
            let op = issued.operation();
            match op {
                SolveOperation::Load { slot: read, .. } if read.index() == slot => return false,
                SolveOperation::Store { slot: written, .. } if written.index() == slot => {
                    stores += 1
                }
                SolveOperation::Store { slot: written, .. } if self.discard[written.index()] => {}
                _ if reads(op, source) => return false,
                _ => {}
            }
        }
        stores == 1
    }
}

fn reads(op: &SolveOperation, source: usize) -> bool {
    let mut used = false;
    op.visit_input_registers(|r| used |= r.index() == source);
    used
}
