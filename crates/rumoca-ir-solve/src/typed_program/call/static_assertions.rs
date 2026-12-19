//! Prove an observation inert for every typed input by following all checked
//! effects with the structural Integer and Boolean values fixed by the body.

use super::{SolvePureCallOwner, SolvePureCallOwnerId, SolvePureCallSite, SolveRecursiveGroup};
use crate::typed_program::integer_interval::{
    fold_integer_compare, fold_scalar_binary, fold_scalar_unary,
};
use crate::{
    FaultClass, SolveOperation as Op, SolveProgramRegion, SolveRegisterId, SolveStorageClass,
    SolveTensorViewAxis, SolveValueKind, TypedProgram,
};
use rumoca_core::StructuredIndexDomain;
use std::sync::Arc;

pub(super) fn always_pass(
    owners: &[SolvePureCallOwner],
    groups: &[SolveRecursiveGroup],
    site: &SolvePureCallSite,
) -> bool {
    let Some(owner) = owners.get(site.owner().index() as usize) else {
        return false;
    };
    if !Arc::ptr_eq(&owner.proof_issuer, site.proof_issuer()) || owner.assertion_flow().is_none() {
        return false;
    }
    let mut proof = Proof {
        owners,
        groups,
        remaining: 16_384,
        depth: 0,
    };
    let inputs = vec![Known::Unknown; site.inputs().len()];
    proof.owner(site.owner(), &inputs).is_some_and(|values| {
        site.outputs()
            .iter()
            .zip(values)
            .all(|(output, value)| output.assertion_level().is_none() || value == Known::Scalar(1))
    })
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
enum Known {
    #[default]
    Unknown,
    Scalar(i64),
    Tensor(Arc<[i64]>),
}

impl Known {
    fn scalar(&self) -> Option<i64> {
        match self {
            Self::Scalar(value) => Some(*value),
            _ => None,
        }
    }

    fn element(&self, index: usize) -> Self {
        match self {
            Self::Tensor(values) => values
                .get(index)
                .map_or(Self::Unknown, |&v| Self::Scalar(v)),
            _ => Self::Unknown,
        }
    }

    fn common(first: Self, second: Self) -> Self {
        if first == second {
            first
        } else {
            Self::Unknown
        }
    }
}

struct Proof<'table> {
    owners: &'table [SolvePureCallOwner],
    groups: &'table [SolveRecursiveGroup],
    remaining: usize,
    depth: usize,
}

struct Frame<'program> {
    program: &'program TypedProgram,
    registers: Vec<Known>,
    slots: Vec<Known>,
}

impl Proof<'_> {
    fn owner(&mut self, id: SolvePureCallOwnerId, inputs: &[Known]) -> Option<Vec<Known>> {
        let owner = self.owners.get(id.index() as usize)?;
        if self.groups.iter().any(|group| group.contains(id)) {
            return None;
        }
        self.body(owner.body(), inputs)
    }

    fn body(&mut self, program: &TypedProgram, inputs: &[Known]) -> Option<Vec<Known>> {
        if self.depth == 64 {
            return None;
        }
        self.depth += 1;
        let result = self.frame(program, inputs);
        self.depth -= 1;
        result
    }

    fn frame(&mut self, program: &TypedProgram, inputs: &[Known]) -> Option<Vec<Known>> {
        if !program.assigned_state_inputs().is_empty()
            || !program.assigned_state_outputs().is_empty()
        {
            return None;
        }
        // Count frames as well as operations so a long chain of empty
        // regions cannot evade the bound.
        self.remaining = self
            .remaining
            .checked_sub(program.operations().len().max(1))?;
        let mut frame = Frame {
            program,
            registers: vec![Known::Unknown; program.register_types().len()],
            slots: vec![Known::Unknown; program.slots().len()],
        };
        let mut inputs = inputs.iter();
        for slot in program.slots() {
            if slot.storage() == SolveStorageClass::Input {
                frame.slots[slot.id().index()] = inputs.next()?.clone();
            }
        }
        if inputs.next().is_some() {
            return None;
        }
        for (index, operation) in program.operations().iter().enumerate() {
            if !self.operation(&mut frame, operation.operation())?
                && program.fault_class(index) != FaultClass::CannotFault
            {
                return None;
            }
        }
        Some(
            program
                .slots()
                .iter()
                .filter(|slot| slot.storage() == SolveStorageClass::Output)
                .map(|slot| frame.slots[slot.id().index()].clone())
                .collect(),
        )
    }

    fn operation(&mut self, frame: &mut Frame<'_>, operation: &Op) -> Option<bool> {
        match operation {
            Op::Store { slot, source } => {
                frame.slots[slot.index()] = frame.read(*source).clone();
                Some(true)
            }
            Op::CheckAssertion { condition, .. } => {
                (frame.read(*condition).scalar() == Some(1)).then_some(true)
            }
            Op::Call {
                owner,
                arguments,
                destinations,
                state_arguments,
                state_destinations,
                runtime_destinations,
                runtime_arguments,
                ..
            } if state_arguments.is_empty()
                && state_destinations.is_empty()
                && runtime_arguments.is_empty()
                && runtime_destinations.is_empty() =>
            {
                let values = self.owner(*owner, &frame.read_all(arguments))?;
                frame.write_all(destinations, values);
                Some(true)
            }
            Op::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => {
                let values = self.branch(
                    frame.read(*condition),
                    &frame.read_all(captures),
                    if_true.body(),
                    else_ifs,
                    otherwise.body(),
                )?;
                frame.write_all(destinations, values);
                Some(true)
            }
            Op::Map {
                domain,
                captures,
                body,
                ..
            } => {
                self.trace_loop(domain, &[], &frame.read_all(captures), body)?;
                Some(true)
            }
            Op::Fold {
                domain,
                initial,
                captures,
                destinations,
                transition,
                continuation: None,
                state_captures,
            } if state_captures.is_empty() => {
                let values = self.trace_loop(
                    domain,
                    &frame.read_all(initial),
                    &frame.read_all(captures),
                    transition,
                )?;
                frame.write_all(destinations, values);
                Some(true)
            }
            _ => frame.leaf(operation),
        }
    }

    /// `if condition then if_true elseif … else otherwise`: a known guard
    /// selects its side, and each value an attempted guard rebinds replaces
    /// that position for the rest of the chain.
    fn branch(
        &mut self,
        condition: &Known,
        inputs: &[Known],
        if_true: &TypedProgram,
        else_ifs: &[crate::SolveConditionalArm],
        otherwise: &TypedProgram,
    ) -> Option<Vec<Known>> {
        let rest = |this: &mut Self| match else_ifs.split_first() {
            None => this.body(otherwise, inputs),
            Some((arm, later)) => {
                let guard = this.body(arm.guard().body(), inputs)?;
                let (taken, rebound) = guard.split_first()?;
                let mut entered = inputs.to_vec();
                for (&position, value) in arm.rebinds().iter().zip(rebound) {
                    *entered.get_mut(position)? = value.clone();
                }
                this.branch(taken, &entered, arm.body().body(), later, otherwise)
            }
        };
        match condition.scalar() {
            Some(1) => self.body(if_true, inputs),
            Some(0) => rest(self),
            _ => {
                let true_values = self.body(if_true, inputs)?;
                let false_values = rest(self)?;
                Some(
                    true_values
                        .into_iter()
                        .zip(false_values)
                        .map(|(first, second)| Known::common(first, second))
                        .collect(),
                )
            }
        }
    }

    fn trace_loop(
        &mut self,
        domain: &StructuredIndexDomain,
        initial: &[Known],
        captures: &[Known],
        region: &SolveProgramRegion,
    ) -> Option<Vec<Known>> {
        let mut carried = initial.to_vec();
        for points in domain.index_tuple_iter().ok()? {
            let args = carried
                .iter()
                .chain(captures)
                .cloned()
                .chain(points.into_iter().map(Known::Scalar))
                .collect::<Vec<_>>();
            let results = self.body(region.body(), &args)?;
            // A map has no carried values.
            if !initial.is_empty() {
                carried = results;
            }
        }
        Some(carried)
    }
}

impl Frame<'_> {
    fn checked_view(&mut self, op: &Op) -> Option<bool> {
        match op {
            Op::ProjectView {
                aggregate, axes, ..
            }
            | Op::UpdateView {
                aggregate, axes, ..
            } => {
                self.check_view(*aggregate, axes)?;
                Some(true)
            }
            Op::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => {
                let offset = self.index(*aggregate, indices)?;
                self.registers[destination.index()] = self.read(*aggregate).element(offset);
                Some(true)
            }
            Op::UpdateElement {
                aggregate, indices, ..
            } => {
                self.index(*aggregate, indices)?;
                Some(true)
            }
            _ => Some(false),
        }
    }
    fn read(&self, register: SolveRegisterId) -> &Known {
        &self.registers[register.index()]
    }

    fn read_all(&self, registers: &[SolveRegisterId]) -> Vec<Known> {
        registers
            .iter()
            .map(|&reg| self.read(reg).clone())
            .collect()
    }

    fn write_all(&mut self, registers: &[SolveRegisterId], values: Vec<Known>) {
        for (&register, value) in registers.iter().zip(values) {
            self.registers[register.index()] = value;
        }
    }

    fn dimensions(&self, aggregate: SolveRegisterId) -> &[u32] {
        self.program.register_types()[aggregate.index()].dimensions()
    }

    fn offset(&self, index: SolveRegisterId, extent: u32) -> Option<usize> {
        let value = self.read(index).scalar()?;
        (1..=i64::from(extent))
            .contains(&value)
            .then(|| (value - 1) as usize)
    }

    fn index(&self, aggregate: SolveRegisterId, indices: &[SolveRegisterId]) -> Option<usize> {
        indices
            .iter()
            .zip(self.dimensions(aggregate))
            .try_fold(0, |offset, (&index, &extent)| {
                Some(offset * extent as usize + self.offset(index, extent)?)
            })
    }

    fn check_view(&self, aggregate: SolveRegisterId, axes: &[SolveTensorViewAxis]) -> Option<()> {
        for (axis, &extent) in axes.iter().zip(self.dimensions(aggregate)) {
            match *axis {
                SolveTensorViewAxis::Index(index) => {
                    self.offset(index, extent)?;
                }
                SolveTensorViewAxis::Window {
                    start,
                    extent: window,
                } => {
                    self.offset(start, extent.checked_sub(window)?.checked_add(1)?)?;
                }
                SolveTensorViewAxis::Span { .. } => {}
            }
        }
        Some(())
    }

    fn leaf(&mut self, op: &Op) -> Option<bool> {
        let (destination, value) = match op {
            Op::Load { slot, destination } => (*destination, self.slots[slot.index()].clone()),
            Op::Constant { destination, value } => (
                *destination,
                match value.kind() {
                    SolveValueKind::Integer(n) => Known::Scalar(n),
                    SolveValueKind::Boolean(b) => Known::Scalar(i64::from(b)),
                    _ => Known::Unknown,
                },
            ),
            Op::ConstructAggregate {
                destination,
                elements,
            } => (*destination, self.aggregate(elements)),
            Op::Unary {
                destination,
                operator,
                operand,
            } => {
                let ty = self.program.register_types()[destination.index()].element_type();
                let Some(value) = self.read(*operand).scalar() else {
                    return Some(false);
                };
                (
                    *destination,
                    Known::Scalar(fold_scalar_unary(ty, *operator, value)?),
                )
            }
            Op::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let ty = self.program.register_types()[destination.index()].element_type();
                let Some(pair) = self.read(*lhs).scalar().zip(self.read(*rhs).scalar()) else {
                    return Some(false);
                };
                (
                    *destination,
                    Known::Scalar(fold_scalar_binary(ty, *operator, pair)?),
                )
            }
            Op::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let Some((lhs, rhs)) = self.read(*lhs).scalar().zip(self.read(*rhs).scalar())
                else {
                    return Some(false);
                };
                (
                    *destination,
                    Known::Scalar(i64::from(fold_integer_compare(*operator, lhs, rhs))),
                )
            }
            Op::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                let value = match self.read(*condition).scalar() {
                    Some(1) => self.read(*if_true).clone(),
                    Some(0) => self.read(*if_false).clone(),
                    _ => Known::Unknown,
                };
                (*destination, value)
            }
            Op::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                let offset = indices
                    .iter()
                    .zip(self.dimensions(*aggregate))
                    .fold(0, |offset, (&index, &extent)| {
                        offset * extent as usize + index as usize
                    });
                (*destination, self.read(*aggregate).element(offset))
            }
            _ => return self.checked_view(op),
        };
        self.registers[destination.index()] = value;
        Some(true)
    }

    fn aggregate(&self, elements: &[SolveRegisterId]) -> Known {
        let Some(values) = elements
            .iter()
            .map(|&reg| self.read(reg).scalar())
            .collect::<Option<Vec<_>>>()
        else {
            return Known::Unknown;
        };
        Known::Tensor(values.into())
    }
}
