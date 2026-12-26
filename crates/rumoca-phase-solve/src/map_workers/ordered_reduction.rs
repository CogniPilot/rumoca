use super::{SolveMapWorkers, prove_workers_for_arithmetic};
use rumoca_ir_solve::{
    SolveBinaryOperator, SolveDeviceArithmetic, SolveOperation as Op, SolvePureCallOutputKind,
    SolvePureCallOwner, SolvePureCallOwnerId, SolvePureCallTable, SolveRegisterId, SolveScalarType,
    SolveSpannedOperation, SolveTensorViewAxis, SolveValueKind, TypedProgram,
};

const OFFSETS: [u32; 5] = [16, 8, 4, 2, 1];
const LANES: u32 = 2 * OFFSETS[0];

/// An adjacent sole consumer that adds each column of a 32-point map in the
/// certified offset and operand order. A schedule must still complete the
/// map's worker join before publishing a result.
#[derive(Debug)]
pub struct SolveOrderedLaneReduction<'table> {
    ordinal: usize,
    owner: &'table SolvePureCallOwner,
    columns: u32,
}

impl<'table> SolveOrderedLaneReduction<'table> {
    /// The call ordinal in the map's enclosing program and the exact callee.
    #[must_use]
    pub const fn consumer(&self) -> (usize, &'table SolvePureCallOwner) {
        (self.ordinal, self.owner)
    }

    /// Each stage adds the lower half on the left and the upper half on the
    /// right, retaining the lower half. Columns are independent.
    #[must_use]
    pub const fn offsets(&self) -> &[u32; 5] {
        &OFFSETS
    }

    #[must_use]
    pub const fn columns(&self) -> u32 {
        self.columns
    }
}

/// One callable fused stage. Its inputs are the exact map captures in the
/// original capture order. Callers supply the captures for the original site.
#[derive(Debug)]
pub struct SolveOrderedLaneStage<'table> {
    map: SolveMapWorkers<'table>,
    reduction: SolveOrderedLaneReduction<'table>,
    worker: &'table TypedProgram,
    captures: &'table [SolveRegisterId],
}

impl<'table> SolveOrderedLaneStage<'table> {
    /// A root operation of its exact primal owner, in table order.
    pub const fn site(&self) -> (SolvePureCallOwnerId, usize) {
        (self.map.owner, self.map.operation)
    }

    pub const fn map(&self) -> &SolveMapWorkers<'table> {
        &self.map
    }

    pub const fn reduction(&self) -> &SolveOrderedLaneReduction<'table> {
        &self.reduction
    }

    /// The original point body. Its last input is the one proved binder.
    pub const fn worker(&self) -> &'table TypedProgram {
        self.worker
    }

    /// Registers supplied as immutable captures before the binder input.
    pub const fn captures(&self) -> &'table [SolveRegisterId] {
        self.captures
    }
}

/// Select callable root stages for the admitted warp arithmetic. The numeric
/// entry can use this proof without re-discovering dependencies or the tree.
pub fn prove_ordered_lane_stages(
    table: &SolvePureCallTable,
    arithmetic: SolveDeviceArithmetic,
) -> Vec<SolveOrderedLaneStage<'_>> {
    if arithmetic != SolveDeviceArithmetic::NvptxF32 {
        return Vec::new();
    }
    prove_workers_for_arithmetic(table, arithmetic)
        .maps
        .into_iter()
        .filter_map(|map| {
            let (owner, body, ordinal) = map.site();
            if !std::ptr::eq(table.owner(owner)?.body(), body) {
                return None;
            }
            let Op::Map { body, captures, .. } = body.operations()[ordinal].operation() else {
                return None;
            };
            let reduction = map.ordered_lane_reduction()?;
            Some(SolveOrderedLaneStage {
                map,
                reduction,
                worker: body.body(),
                captures,
            })
        })
        .collect()
}

impl<'table> SolveMapWorkers<'table> {
    /// Derive the exact reduction from the map's checked table and use site.
    #[must_use]
    pub fn ordered_lane_reduction(&self) -> Option<SolveOrderedLaneReduction<'table>> {
        if self.domain.binders.len() != 1 || self.domain.scalar_count().ok()? != LANES as usize {
            return None;
        }
        let ordinal = self.operation + 1;
        let Op::Map { destination, .. } = self.enclosing.operations()[self.operation].operation()
        else {
            return None;
        };
        let Op::Call {
            owner,
            arguments,
            destinations,
            assertion_forwarding,
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
        } = self.enclosing.operations().get(ordinal)?.operation()
        else {
            return None;
        };
        if arguments.as_ref() != [*destination]
            || destinations.len() != 1
            || !assertion_forwarding.is_empty()
            || !state_arguments.is_empty()
            || !state_destinations.is_empty()
            || !runtime_arguments.is_empty()
            || !runtime_destinations.is_empty()
            || self.enclosing.register_last_reads()[destination.index()] != Some(ordinal)
        {
            return None;
        }
        let owner = self.table.owner(*owner)?;
        let columns = ordered_sum_columns(owner)?;
        Some(SolveOrderedLaneReduction {
            ordinal,
            owner,
            columns,
        })
    }
}

fn ordered_sum_columns(owner: &SolvePureCallOwner) -> Option<u32> {
    let ([input], [output]) = (owner.inputs(), owner.outputs()) else {
        return None;
    };
    let [LANES, columns] = input.dimensions() else {
        return None;
    };
    let program = owner.body();
    if *columns == 0
        || !matches!(input.element_type(), SolveScalarType::Real { .. })
        || output.kind() != SolvePureCallOutputKind::Result
        || output.value_type().dimensions() != [*columns]
        || output.value_type().element_type() != input.element_type()
        || program.slots().len() != 2
    {
        return None;
    }
    let (first, rest) = program.operations().split_first()?;
    let Op::Load { destination, slot } = first.operation() else {
        return None;
    };
    if slot.index() != 0 {
        return None;
    }
    let (stages, finish) = rest.split_at_checked(3 * (OFFSETS.len() - 1))?;
    let mut previous = *destination;
    for (operations, offset) in stages.as_chunks::<3>().0.iter().zip(OFFSETS) {
        previous = half_sum(program, operations, previous, offset, *columns)?;
    }
    final_sum(finish, previous, *columns).then_some(*columns)
}

fn half_sum(
    program: &TypedProgram,
    operations: &[SolveSpannedOperation],
    previous: SolveRegisterId,
    offset: u32,
    columns: u32,
) -> Option<SolveRegisterId> {
    let [left, right, add] = operations else {
        return None;
    };
    let project = |op: &SolveSpannedOperation, first| match op.operation() {
        Op::ProjectSlice {
            destination,
            aggregate,
            origin,
        } if *aggregate == previous
            && origin.as_ref() == [first, 0]
            && program.register_types()[destination.index()].dimensions() == [offset, columns] =>
        {
            Some(*destination)
        }
        _ => None,
    };
    addition(add.operation(), project(left, 0)?, project(right, offset)?)
}

fn final_sum(
    operations: &[SolveSpannedOperation],
    previous: SolveRegisterId,
    columns: u32,
) -> bool {
    let [left_index, left, right_index, right, add, store] = operations else {
        return false;
    };
    let project = |index: &SolveSpannedOperation, view: &SolveSpannedOperation, row| match (
        index.operation(),
        view.operation(),
    ) {
        (
            Op::Constant {
                destination: index,
                value,
            },
            Op::ProjectView {
                destination,
                aggregate,
                axes,
            },
        ) if *aggregate == previous
            && value.kind() == SolveValueKind::Integer(row)
            && axes.as_ref()
                == [
                    SolveTensorViewAxis::Index(*index),
                    SolveTensorViewAxis::Span {
                        origin: 0,
                        extent: columns,
                    },
                ] =>
        {
            Some(*destination)
        }
        _ => None,
    };
    let (Some(left), Some(right)) = (project(left_index, left, 1), project(right_index, right, 2))
    else {
        return false;
    };
    matches!(store.operation(), Op::Store { slot, source }
        if slot.index() == 1 && addition(add.operation(), left, right) == Some(*source))
}

fn addition(op: &Op, left: SolveRegisterId, right: SolveRegisterId) -> Option<SolveRegisterId> {
    match op {
        Op::Binary {
            destination,
            operator: SolveBinaryOperator::Add,
            lhs,
            rhs,
        } if *lhs == left && *rhs == right => Some(*destination),
        _ => None,
    }
}
