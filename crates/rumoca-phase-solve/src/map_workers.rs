//! Scalar worker admission for a pointwise Map and its linked calls.

mod ordered_reduction;
#[cfg(test)]
mod tests;

pub use ordered_reduction::{
    SolveOrderedLaneReduction, SolveOrderedLaneStage, prove_ordered_lane_stages,
};

use rumoca_core::StructuredIndexDomain;
use rumoca_core::native_body::NativeBody;
use rumoca_ir_solve::{
    FaultClass, SolveDeviceArithmetic, SolveIntegerIntervals, SolveOperation,
    SolvePureCallOutputKind, SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat,
    SolveSlotAccess, SolveStorageClass, SolveTargetProfile, SolveValueKind, TypedProgram,
};

/// How independently executed map points may complete.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SolveMapCompletion {
    /// Each point is total and can write its own slice of the map result.
    Infallible,
    /// Keep results and statuses private until the join succeeds. If any point
    /// failed, report the first failing point in the original domain order.
    OrderedFault,
}

/// Proof that one exact primal Map can use independent scalar workers.
/// Each point must use the original scalar body and the selected arithmetic.
#[derive(Debug)]
pub struct SolveMapWorkers<'table> {
    table: &'table SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    enclosing: &'table TypedProgram,
    operation: usize,
    domain: &'table StructuredIndexDomain,
    device_arithmetic: SolveDeviceArithmetic,
    completion: SolveMapCompletion,
}

impl<'table> SolveMapWorkers<'table> {
    /// The owner and exact operation within its enclosing program or region.
    #[must_use]
    pub const fn site(&self) -> (SolvePureCallOwnerId, &'table TypedProgram, usize) {
        (self.owner, self.enclosing, self.operation)
    }

    /// The original ordered binder domain, in compact form.
    #[must_use]
    pub const fn domain(&self) -> &'table StructuredIndexDomain {
        self.domain
    }

    /// Device arithmetic required when executing this proof's scalar body.
    #[must_use]
    pub const fn device_arithmetic(&self) -> SolveDeviceArithmetic {
        self.device_arithmetic
    }

    /// The sole consumer of the map result when the next call receives the
    /// whole aggregate and its literal point count. The callee's arithmetic
    /// needs its own proof before a target can fuse that call with the map.
    #[must_use]
    pub fn full_domain_consumer(&self) -> Option<(usize, SolvePureCallOwnerId)> {
        let operations = self.enclosing.operations();
        let SolveOperation::Map { destination, .. } = operations[self.operation].operation() else {
            return None;
        };
        let [literal, call, ..] = &operations[self.operation + 1..] else {
            return None;
        };
        let SolveOperation::Constant {
            destination: width,
            value,
        } = literal.operation()
        else {
            return None;
        };
        let count = i64::try_from(self.domain.scalar_count().ok()?).ok()?;
        if *width == *destination || value.kind() != SolveValueKind::Integer(count) {
            return None;
        }
        let SolveOperation::Call {
            owner, arguments, ..
        } = call.operation()
        else {
            return None;
        };
        let ordinal = self.operation + 2;
        (arguments.as_ref() == [*destination, *width]
            && self.enclosing.register_last_reads()[destination.index()] == Some(ordinal))
        .then_some((ordinal, *owner))
    }

    /// The completion policy that a physical worker plan must implement.
    #[must_use]
    pub const fn completion(&self) -> SolveMapCompletion {
        self.completion
    }
}

/// Prove independent scalar workers for the exact installed primal call table.
/// The pass reuses the Solve entry facts and visits each owner once in call order.
#[must_use]
pub fn prove_map_workers<'table>(
    table: &'table SolvePureCallTable,
    target: &SolveTargetProfile,
) -> Vec<SolveMapWorkers<'table>> {
    prove_workers_for_arithmetic(table, target.device_arithmetic())
}

fn prove_workers_for_arithmetic(
    table: &SolvePureCallTable,
    arithmetic: SolveDeviceArithmetic,
) -> Vec<SolveMapWorkers<'_>> {
    if arithmetic == SolveDeviceArithmetic::NvptxF32
        && table.arithmetic().real_format() != SolveRealFormat::Binary32
    {
        return Vec::new();
    }
    let mut checker = WorkerChecker {
        table,
        arithmetic,
        owners: Vec::with_capacity(table.owners().len()),
        maps: Vec::new(),
    };
    for owner in table.owners() {
        let id = owner.id();
        let class = if table.recursive_group(id).is_some() {
            FaultClass::HasEffect
        } else {
            let body = checker.body(id, owner.body().integer_intervals());
            if owner
                .outputs()
                .iter()
                .all(|output| output.kind() == SolvePureCallOutputKind::Result)
            {
                body
            } else {
                FaultClass::HasEffect
            }
        };
        checker.owners.push(class);
    }
    checker.maps
}

struct WorkerChecker<'table> {
    table: &'table SolvePureCallTable,
    arithmetic: SolveDeviceArithmetic,
    owners: Vec<FaultClass>,
    maps: Vec<SolveMapWorkers<'table>>,
}

impl<'table> WorkerChecker<'table> {
    fn body(
        &mut self,
        owner: SolvePureCallOwnerId,
        entered: SolveIntegerIntervals<'table>,
    ) -> FaultClass {
        let program = entered.program();
        let mut body = FaultClass::CannotFault;
        for (index, spanned) in program.operations().iter().enumerate() {
            let op = spanned.operation();
            let (Some(regions), Some(base)) = (entered.regions(index), entered.fault_class(index))
            else {
                return FaultClass::HasEffect;
            };
            let local = regions
                .map(|region| self.body(owner, region))
                .fold(FaultClass::CannotFault, FaultClass::join);
            let own = self.operation(program, op, local, base);
            if let SolveOperation::Map { domain, .. } = op {
                self.record(owner, program, index, domain, own);
            }
            body = body.join(own);
        }
        body
    }

    fn operation(
        &self,
        program: &TypedProgram,
        op: &SolveOperation,
        local: FaultClass,
        base: FaultClass,
    ) -> FaultClass {
        use FaultClass::{CannotFault, HasEffect};
        use SolveOperation as O;
        match op {
            O::Map { .. } | O::Conditional { .. } => local,
            O::Fold { state_captures, .. } if state_captures.is_empty() => local,
            O::Load { slot, .. } => {
                let slot = &program.slots()[slot.index()];
                match (slot.storage(), slot.access()) {
                    (SolveStorageClass::Input, SolveSlotAccess::ReadOnly)
                    | (SolveStorageClass::Output, _) => CannotFault,
                    _ => HasEffect,
                }
            }
            O::Store { slot, .. }
                if program.slots()[slot.index()].storage() == SolveStorageClass::Output =>
            {
                CannotFault
            }
            O::Call {
                owner,
                assertion_forwarding,
                state_arguments,
                state_destinations,
                runtime_arguments,
                runtime_destinations,
                ..
            } if assertion_forwarding.is_empty()
                && state_arguments.is_empty()
                && state_destinations.is_empty()
                && runtime_arguments.is_empty()
                && runtime_destinations.is_empty() =>
            {
                self.owners
                    .get(owner.index() as usize)
                    .copied()
                    .unwrap_or(HasEffect)
            }
            O::Native {
                body: NativeBody::Ptx(_),
                ..
            } if self.arithmetic == SolveDeviceArithmetic::NvptxF32 => CannotFault,
            O::RuntimeTensor { .. } => HasEffect,
            _ => base,
        }
    }

    fn record(
        &mut self,
        owner: SolvePureCallOwnerId,
        enclosing: &'table TypedProgram,
        operation: usize,
        domain: &'table StructuredIndexDomain,
        class: FaultClass,
    ) {
        let completion = match class {
            FaultClass::CannotFault => SolveMapCompletion::Infallible,
            FaultClass::MayFault(_) => SolveMapCompletion::OrderedFault,
            FaultClass::HasEffect => return,
        };
        self.maps.push(SolveMapWorkers {
            table: self.table,
            owner,
            enclosing,
            operation,
            domain,
            device_arithmetic: self.arithmetic,
            completion,
        });
    }
}
