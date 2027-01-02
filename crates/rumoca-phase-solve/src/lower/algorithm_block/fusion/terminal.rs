// SPDX-License-Identifier: Apache-2.0
//! Prove a destination for each terminal update in the deployed method.
//! Keep its scalar operand read at exactly the original ordinal. No extension
//! of register lifetimes, arithmetic substitution, or FP finiteness premise.

use super::*;
use rumoca_ir_solve::{SolveOperation as Op, SolveRegisterId as Reg, SolveValueKind, TypedProgram};

/// Operation ordinals and register/slot IDs belong to this deployed lifecycle method only.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
#[non_exhaustive]
pub struct TerminalPlan {
    /// None preserves the typed operation unchanged.
    pub operations: Vec<Option<Action>>,
    /// Sorted, distinct aggregate output slots with no intermediate publication.
    pub direct: Vec<usize>,
    /// Sorted registers whose definitions have no remaining consumers.
    pub elided: Vec<usize>,
    /// Returned status on the normal path. ABI precondition failures stay intact.
    pub normal_status: u32,
    /// Every surviving operand has a home outside this method's scratch frame.
    /// Scalar locals may still require compiler stack space.
    pub scratch_free: bool,
}

#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Action {
    Skip,
    /// Store the original UpdateElement value to these zero-based coordinates.
    Cell {
        slot: usize,
        indices: Vec<usize>,
    },
}

impl RefinedAlgorithmBlock {
    /// Only the checked call-sharing deployment can request this specialization.
    /// Status slots are internal and observed solely through the returned mask.
    /// Backends must preserve disjoint block fields and publish that mask.
    #[must_use]
    pub fn terminal_plan(&self) -> Option<TerminalPlan> {
        self.terminal_for(SolveBlockMethodKind::DoStep)
    }

    /// Only literal publication can omit the initializer's rollback storage.
    /// A distinct proof is required even if DoStep needs no working memory.
    #[must_use]
    pub fn terminal_initialization_plan(&self) -> Option<TerminalPlan> {
        let kind = SolveBlockMethodKind::InitializeStatesAndOutputs;
        if self.method(kind).program().operations().iter().any(|op| {
            !matches!(
                op.operation(),
                Op::Constant { .. } | Op::Fill { .. } | Op::UpdateElement { .. } | Op::Store { .. }
            )
        }) {
            return None;
        }
        self.terminal_for(kind).filter(|plan| plan.scratch_free)
    }

    fn terminal_for(&self, kind: SolveBlockMethodKind) -> Option<TerminalPlan> {
        self.fusion.as_ref()?;
        let program = self.method(kind).program();
        let mut plan = check(program)?;
        let frame = self.workspace().methods().get(kind as usize)?;
        // Compact frames have separate handoff and uniform-value policies.
        // Only omit an ordinary, unnested frame without any private members.
        if !self.workspace().compact()
            && frame.members().is_empty()
            && let [root] = frame.programs()
            && root.path().is_empty()
        {
            plan.scratch_free = outside_frame(program, &plan, root.pool_of());
        }
        Some(plan)
    }
}

/// `check` has excluded faults, helpers, late reads and non-output stores.
/// The only surviving aggregate values can be immutable Real input loads.
/// Vectors can alias their public field. Higher ranks need a flat mirror.
/// All aggregate output stores are direct, including matrix cells. Check
/// the actual issued pools too, so a future placement change fails closed.
fn outside_frame(program: &TypedProgram, plan: &TerminalPlan, pools: &[Option<usize>]) -> bool {
    if pools.len() != program.register_types().len()
        || pools
            .iter()
            .enumerate()
            .any(|(id, pool)| pool.is_some() && plan.elided.binary_search(&id).is_err())
    {
        return false;
    }
    program.operations().iter().all(|op| match op.operation() {
        Op::Load { slot, .. } => program
            .slots()
            .get(slot.index())
            .is_some_and(|input| input.value_type().dimensions().len() <= 1),
        _ => true,
    })
}

fn status_prefix(program: &TypedProgram, plan: &mut TerminalPlan) -> Option<()> {
    let mut status: BTreeSet<_> = program
        .slots()
        .iter()
        .filter(|s| s.storage() == SolveStorageClass::SignalStatus)
        .map(|s| s.id().index())
        .collect();
    let ops = program.operations();
    let Op::Constant { destination, value } = ops.first()?.operation() else {
        return None;
    };
    if status.len() != SIGNALS.len()
        || value.kind() != SolveValueKind::Boolean(false)
        || !program.is_prunable(0)
    {
        return None;
    }
    for op in ops.get(1..=SIGNALS.len())? {
        let Op::Store { slot, source } = op.operation() else {
            return None;
        };
        if source != destination || !status.remove(&slot.index()) {
            return None;
        }
    }
    plan.operations[..=SIGNALS.len()].fill(Some(Action::Skip));
    plan.elided.push(destination.index());
    Some(())
}

#[derive(Default)]
struct Proof {
    literals: BTreeMap<usize, (usize, SolveValueKind)>,
    retained: BTreeSet<usize>,
    outputs: BTreeSet<usize>,
    chain: Option<Chain>,
}

struct Chain {
    last: Reg,
    cells: Vec<(usize, Vec<usize>)>,
}

fn row_major(
    literals: &BTreeMap<usize, (usize, SolveValueKind)>,
    shape: &[u32],
    indices: &[Reg],
    expected: usize,
) -> Option<Vec<usize>> {
    let mut offset = 0usize;
    let mut coordinates = Vec::new();
    for (reg, &extent) in indices.iter().zip(shape) {
        let (_, SolveValueKind::Integer(index)) = literals.get(&reg.index())? else {
            return None;
        };
        let index = usize::try_from(*index).ok()?.checked_sub(1)?;
        if index >= extent as usize {
            return None;
        }
        offset = offset.checked_mul(extent as usize)?.checked_add(index)?;
        coordinates.push(index);
    }
    (shape.len() == indices.len() && offset == expected).then_some(coordinates)
}

impl Proof {
    fn step(&mut self, program: &TypedProgram, i: usize, plan: &mut TerminalPlan) -> Option<()> {
        let op = program.operations().get(i)?.operation();
        // The Solve fault classification proves input bounds too. Stores are
        // effects and require the separate destination check below.
        if !matches!(op, Op::Store { .. }) && !program.is_prunable(i) {
            return None;
        }
        let before_outputs = self.outputs.is_empty() && self.chain.is_none();
        match op {
            Op::Constant { destination, value }
                if !matches!(value.kind(), SolveValueKind::Boolean(_)) =>
            {
                self.literals.insert(destination.index(), (i, value.kind()));
            }
            Op::Load { slot, .. } if before_outputs => {
                let input = program.slots().get(slot.index())?;
                if input.storage() != SolveStorageClass::Input
                    || !matches!(
                        input.value_type().element_type(),
                        SolveScalarType::Real { .. }
                    )
                {
                    return None;
                }
            }
            Op::ProjectElementDynamic { indices, .. } if before_outputs => {
                self.retained.extend(indices.iter().map(|r| r.index()));
            }
            Op::Binary {
                operator:
                    SolveBinaryOperator::Add
                    | SolveBinaryOperator::Subtract
                    | SolveBinaryOperator::Multiply,
                destination,
                lhs,
                rhs,
            } if before_outputs => {
                let ty = program.register_types().get(destination.index())?;
                if !ty.dimensions().is_empty()
                    || !matches!(ty.element_type(), SolveScalarType::Real { .. })
                {
                    return None;
                }
                self.retained.extend([lhs.index(), rhs.index()]);
            }
            Op::Fill { destination, .. } if self.chain.is_none() => {
                self.chain = Some(Chain {
                    last: *destination,
                    cells: Vec::new(),
                });
                plan.operations[i] = Some(Action::Skip);
                plan.elided.push(destination.index());
            }
            Op::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => {
                let chain = self.chain.as_mut()?;
                if *aggregate != chain.last {
                    return None;
                }
                let shape = program
                    .register_types()
                    .get(aggregate.index())?
                    .dimensions();
                let coordinates = row_major(&self.literals, shape, indices, chain.cells.len())?;
                chain.last = *destination;
                chain.cells.push((i, coordinates));
                self.retained.insert(value.index());
                plan.elided.push(destination.index());
            }
            Op::Store { slot, source } => {
                let target = program.slots().get(slot.index())?;
                if target.storage() != SolveStorageClass::Output
                    || !self.outputs.insert(slot.index())
                {
                    return None;
                }
                self.publish(target.value_type(), *source, slot.index(), i, plan)?;
            }
            _ => return None,
        }
        Some(())
    }

    fn publish(
        &mut self,
        ty: &SolveValueType,
        source: Reg,
        slot: usize,
        i: usize,
        plan: &mut TerminalPlan,
    ) -> Option<()> {
        if !matches!(ty.element_type(), SolveScalarType::Real { .. }) {
            return None;
        }
        if ty.dimensions().is_empty() && self.chain.is_none() {
            self.retained.insert(source.index());
            return Some(());
        }
        let chain = self.chain.take()?;
        if chain.last != source
            || ty.scalar_count() <= 1
            || ty.dimensions().len() > 2
            || chain.cells.len() != ty.scalar_count() as usize
        {
            return None;
        }
        for (ordinal, indices) in chain.cells {
            plan.operations[ordinal] = Some(Action::Cell { slot, indices });
        }
        plan.operations[i] = Some(Action::Skip);
        plan.direct.push(slot);
        Some(())
    }
}

fn check(program: &TypedProgram) -> Option<TerminalPlan> {
    let mut plan = TerminalPlan {
        operations: vec![None; program.operations().len()],
        direct: Vec::new(),
        elided: Vec::new(),
        normal_status: 0,
        scratch_free: false,
    };
    status_prefix(program, &mut plan)?;
    let mut proof = Proof::default();
    for i in SIGNALS.len() + 1..plan.operations.len() {
        proof.step(program, i, &mut plan)?;
    }
    if proof.chain.is_some() || plan.direct.is_empty() {
        return None;
    }
    // Coordinates and the seed may be interned with earlier computations.
    // Retain them whenever any unchanged operation or direct cell reads them.
    for (reg, (i, _)) in proof.literals {
        if !proof.retained.contains(&reg) {
            plan.operations[i] = Some(Action::Skip);
            plan.elided.push(reg);
        }
    }
    plan.direct.sort_unstable();
    plan.elided.sort_unstable();
    Some(plan)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn matrix(points: &[[i64; 2]], signaled: bool, late_read: bool) -> TypedProgram {
        let arithmetic = SolveArithmeticProfile::BINARY64;
        let span = Span::from_offsets(rumoca_core::SourceId::from_source_name("matrix.alg"), 1, 2);
        TypedProgram::construct(arithmetic, |builder| {
            let bit = SolveValue::boolean(signaled);
            let zero = SolveValue::real(arithmetic, 0.0);
            let ty = SolveValueType::tensor(zero.value_type().element_type(), vec![2, 2]).unwrap();
            let input = builder.declare_slot(
                zero.value_type().clone(),
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span,
            )?;
            let output = builder.declare_slot(
                ty,
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                span,
            )?;
            let mut status = Vec::new();
            for _ in SIGNALS {
                status.push(builder.declare_slot(
                    bit.value_type().clone(),
                    SolveStorageClass::SignalStatus,
                    SolveSlotAccess::ReadWrite,
                    span,
                )?);
            }
            let clear = builder.constant(bit, span)?;
            for slot in status {
                builder.store(slot, clear, span)?;
            }
            let seed = builder.constant(zero, span)?;
            let value = builder.constant(SolveValue::real(arithmetic, -0.0), span)?;
            let mut x = builder.fill(seed, vec![2, 2], span)?;
            for point in points {
                let mut indices = Vec::new();
                for &index in point {
                    indices.push(
                        builder.constant(SolveValue::integer(arithmetic, index).unwrap(), span)?,
                    );
                }
                x = builder.update_element(x, value, &indices, span)?;
            }
            builder.store(output, x, span)?;
            if late_read {
                builder.load(input, span)?;
            }
            Ok(())
        })
        .unwrap()
    }

    #[test]
    fn requires_exact_ordered_cover_zero_status_and_no_late_read() {
        let valid = [[1, 1], [1, 2], [2, 1], [2, 2]];
        let program = matrix(&valid, false, false);
        let plan = check(&program).unwrap();
        let mut pools = vec![None; program.register_types().len()];
        assert!(outside_frame(&program, &plan, &pools));
        let retained = pools
            .iter()
            .enumerate()
            .find(|(id, _)| !plan.elided.contains(id))
            .unwrap()
            .0;
        pools[retained] = Some(0);
        assert!(!outside_frame(&program, &plan, &pools));
        assert!(!outside_frame(&program, &plan, &[]));
        let cells: Vec<_> = plan
            .operations
            .iter()
            .filter_map(|a| match a {
                Some(Action::Cell { slot: 1, indices }) => Some(indices.clone()),
                _ => None,
            })
            .collect();
        assert_eq!(cells, [vec![0, 0], vec![0, 1], vec![1, 0], vec![1, 1]]);
        assert!(check(&matrix(&valid, true, false)).is_none());
        assert!(check(&matrix(&valid, false, true)).is_none());
        assert!(check(&matrix(&valid[..3], false, false)).is_none());
        for second in [[1, 1], [2, 1], [1, 3], [1, 0]] {
            let mut bad = valid;
            bad[1] = second;
            assert!(check(&matrix(&bad, false, false)).is_none());
        }
    }
}
