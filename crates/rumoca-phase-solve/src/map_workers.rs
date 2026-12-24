//! Scalar worker admission for a pointwise Map and its linked calls.

mod ordered_reduction;
mod stages;
#[cfg(test)]
mod tests;

pub use ordered_reduction::{
    SolveOrderedLaneReduction, SolveOrderedLaneStage, prove_ordered_lane_stages,
};
pub use stages::{
    SolveMapComposition, SolveMapInput, SolveMapInvocation, SolveMapStage, prepare_map_stages,
};

use rumoca_core::StructuredIndexDomain;
use rumoca_core::native_body::NativeBody;
use rumoca_ir_solve::{
    FaultClass, SolveDeviceArithmetic, SolveHostForks, SolveIntegerIntervals, SolveOperation,
    SolvePureCallOutputKind, SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat,
    SolveRegisterId, SolveSlotAccess, SolveStorageClass, SolveTargetProfile, SolveTensorViewAxis,
    SolveValueKind, TypedProgram,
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

/// Proof that the passes of one Fold can run on independent scalar workers:
/// no pass reads a value another pass writes (SPEC_0040 SOLVE-C104), and the
/// operations of a pass, with the bodies of the functions it calls, complete
/// as [`Self::completion`] says. Each pass must use the original scalar body.
#[derive(Debug)]
pub struct SolveFoldWorkers<'table> {
    owner: SolvePureCallOwnerId,
    enclosing: &'table TypedProgram,
    operation: usize,
    passes: usize,
    work: u64,
    completion: SolveMapCompletion,
    /// The index, among the proofs of one call, of the nearest proven fold
    /// whose pass runs this one.
    parent: Option<usize>,
}

impl<'table> SolveFoldWorkers<'table> {
    /// The owner and exact operation within its enclosing program or region.
    #[must_use]
    pub const fn site(&self) -> (SolvePureCallOwnerId, &'table TypedProgram, usize) {
        (self.owner, self.enclosing, self.operation)
    }

    /// The number of passes: the size of the fold's domain.
    #[must_use]
    pub const fn passes(&self) -> usize {
        self.passes
    }

    /// An estimate of the operations one evaluation of the fold performs:
    /// one per element each operation writes (an update writes its value in
    /// place), a loop's body once per point, a call by its callee's estimate
    /// and a conditional by its costlier arm, saturating at `u64::MAX`.
    #[must_use]
    pub const fn work(&self) -> u64 {
        self.work
    }

    /// The completion policy that a physical worker plan must implement.
    #[must_use]
    pub const fn completion(&self) -> SolveMapCompletion {
        self.completion
    }

    /// Whether the fold runs within a pass of another proven fold of the same
    /// owner body, so that fold's workers already cover its passes.
    #[must_use]
    pub const fn nested(&self) -> bool {
        self.parent.is_some()
    }

    /// Whether the printed loop of this fold keeps nothing between passes but
    /// its binder: it has one binder and no counted limit on a cursor its
    /// transition advances. Its continuation, if any, is an invariant guard
    /// (the proof requires one), tested once before the passes. A limit
    /// counted on the binder then ends no pass early: it is the domain's end
    /// when the guard holds and its start when it does not, so a forked fold
    /// prints the test once in its place.
    fn forkable(&self) -> bool {
        let one_binder = matches!(
            self.enclosing.operations()[self.operation].operation(),
            SolveOperation::Fold { domain, .. } if domain.binders.len() == 1
        );
        one_binder && !self.enclosing.print_plan().has_cursor_limit(self.operation)
    }
}

/// Prove independent scalar workers for the exact installed primal call table.
/// The pass reuses the Solve entry facts and visits each owner once in call order.
#[must_use]
pub fn prove_map_workers<'table>(
    table: &'table SolvePureCallTable,
    target: &SolveTargetProfile,
) -> Vec<SolveMapWorkers<'table>> {
    prove_workers_for_arithmetic(table, target.device_arithmetic()).maps
}

/// Prove independent scalar workers for every Fold of the installed primal
/// call table whose passes are independent, in the same single visit as
/// [`prove_map_workers`].
#[must_use]
pub fn prove_fold_workers<'table>(
    table: &'table SolvePureCallTable,
    target: &SolveTargetProfile,
) -> Vec<SolveFoldWorkers<'table>> {
    prove_workers_for_arithmetic(table, target.device_arithmetic()).folds
}

/// The folds of the installed primal call table whose passes a host target
/// forks onto threads (`[host_forks]`): each proven fold over one binder,
/// printed without a counted limit, whose work reaches the declared
/// `min_work`, unless a fold whose pass runs it already forks. A fold within a
/// pass of a proven fold that does not fork may fork itself. A forked pass
/// runs host arithmetic ([`SolveHostForks::arithmetic`]).
#[must_use]
pub fn host_forks<'table>(
    table: &'table SolvePureCallTable,
    forks: &SolveHostForks,
) -> Vec<SolveFoldWorkers<'table>> {
    let min_work = forks.min_work();
    let folds = prove_workers_for_arithmetic(table, forks.arithmetic()).folds;
    // A parent is recorded after the folds within it, so walking from the
    // last proof decides every parent before its children.
    let mut forks = vec![false; folds.len()];
    let mut under_fork = vec![false; folds.len()];
    for index in (0..folds.len()).rev() {
        under_fork[index] = folds[index]
            .parent
            .is_some_and(|parent| forks[parent] || under_fork[parent]);
        forks[index] =
            !under_fork[index] && folds[index].work >= min_work && folds[index].forkable();
    }
    folds
        .into_iter()
        .zip(forks)
        .filter_map(|(fold, forks)| forks.then_some(fold))
        .collect()
}

/// Every Map and Fold proof of one call table.
struct Workers<'table> {
    maps: Vec<SolveMapWorkers<'table>>,
    folds: Vec<SolveFoldWorkers<'table>>,
}

fn prove_workers_for_arithmetic(
    table: &SolvePureCallTable,
    arithmetic: SolveDeviceArithmetic,
) -> Workers<'_> {
    if arithmetic == SolveDeviceArithmetic::NvptxF32
        && table.arithmetic().real_format() != SolveRealFormat::Binary32
    {
        return Workers {
            maps: Vec::new(),
            folds: Vec::new(),
        };
    }
    let mut checker = WorkerChecker {
        table,
        arithmetic,
        owners: Vec::with_capacity(table.owners().len()),
        work: Vec::with_capacity(table.owners().len()),
        maps: Vec::new(),
        folds: Vec::new(),
    };
    for owner in table.owners() {
        let id = owner.id();
        let (class, work) = if table.recursive_group(id).is_some() {
            (FaultClass::HasEffect, u64::MAX)
        } else {
            let (body, work) = checker.body(id, owner.body().integer_intervals());
            if owner
                .outputs()
                .iter()
                .all(|output| output.kind() == SolvePureCallOutputKind::Result)
            {
                (body, work)
            } else {
                (FaultClass::HasEffect, work)
            }
        };
        checker.owners.push(class);
        checker.work.push(work);
    }
    Workers {
        maps: checker.maps,
        folds: checker.folds,
    }
}

struct WorkerChecker<'table> {
    table: &'table SolvePureCallTable,
    arithmetic: SolveDeviceArithmetic,
    owners: Vec<FaultClass>,
    /// Each visited owner's work estimate, as [`SolveFoldWorkers::work`].
    work: Vec<u64>,
    maps: Vec<SolveMapWorkers<'table>>,
    folds: Vec<SolveFoldWorkers<'table>>,
}

impl<'table> WorkerChecker<'table> {
    /// The fault class and work estimate of one program or region.
    fn body(
        &mut self,
        owner: SolvePureCallOwnerId,
        entered: SolveIntegerIntervals<'table>,
    ) -> (FaultClass, u64) {
        let program = entered.program();
        let mut body = FaultClass::CannotFault;
        let mut work = 0_u64;
        for (index, spanned) in program.operations().iter().enumerate() {
            let op = spanned.operation();
            let (Some(regions), Some(base)) = (entered.regions(index), entered.fault_class(index))
            else {
                return (FaultClass::HasEffect, u64::MAX);
            };
            let arms = matches!(op, SolveOperation::Conditional { .. });
            let within = self.folds.len();
            let (local, inner) = regions
                .map(|region| self.body(owner, region))
                .fold((FaultClass::CannotFault, 0_u64), |joined, region| {
                    join_regions(arms, joined, region)
                });
            let own = self.operation(entered, op, local, base);
            let cost = self.cost(program, op, inner);
            match op {
                SolveOperation::Map { domain, .. } => {
                    self.record(owner, program, index, domain, own);
                }
                SolveOperation::Fold { domain, .. }
                    if entered.independent_passes(index).is_some() =>
                {
                    self.record_fold(owner, program, index, domain, (own, cost), within);
                }
                _ => {}
            }
            body = body.join(own);
            work = work.saturating_add(cost);
        }
        (body, work)
    }

    /// The work estimate of one operation of `program` whose regions cost
    /// `inner`.
    fn cost(&self, program: &TypedProgram, op: &SolveOperation, inner: u64) -> u64 {
        let repeated = match op {
            SolveOperation::Map { domain, .. } | SolveOperation::Fold { domain, .. } => domain
                .scalar_count()
                .ok()
                .and_then(|count| u64::try_from(count).ok())
                .map_or(u64::MAX, |count| count.saturating_mul(inner)),
            SolveOperation::Call { owner, .. } => self
                .work
                .get(owner.index() as usize)
                .copied()
                .unwrap_or(u64::MAX),
            // A load or store binds a value's storage; it computes nothing.
            SolveOperation::Conditional { .. }
            | SolveOperation::Load { .. }
            | SolveOperation::Store { .. } => inner,
            _ => {
                // A tensor operation does one unit of work per element it
                // writes; an update writes only its value, in place.
                let cells = |register: SolveRegisterId| {
                    program
                        .register_types()
                        .get(register.index())
                        .map_or(1, |value| u64::from(value.scalar_count()))
                };
                let mut written = 0_u64;
                match op {
                    SolveOperation::UpdateElement { value, .. }
                    | SolveOperation::UpdateSlice { value, .. }
                    | SolveOperation::UpdateView { value, .. } => written = cells(*value),
                    _ => op.visit_output_registers(|register| {
                        written = written.saturating_add(cells(register));
                    }),
                }
                inner.saturating_add(written.saturating_sub(1))
            }
        };
        repeated.saturating_add(1)
    }

    fn operation(
        &self,
        entered: SolveIntegerIntervals<'_>,
        op: &SolveOperation,
        local: FaultClass,
        base: FaultClass,
    ) -> FaultClass {
        use FaultClass::{CannotFault, HasEffect};
        use SolveOperation as O;
        let program = entered.program();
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
            O::ProjectView {
                aggregate, axes, ..
            } if proven_view(entered, *aggregate, axes) => CannotFault,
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
        let Some(completion) = completion(class) else {
            return;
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

    fn record_fold(
        &mut self,
        owner: SolvePureCallOwnerId,
        enclosing: &'table TypedProgram,
        operation: usize,
        domain: &'table StructuredIndexDomain,
        (class, work): (FaultClass, u64),
        within: usize,
    ) {
        let (Some(completion), Ok(passes)) = (completion(class), domain.scalar_count()) else {
            return;
        };
        // The proofs recorded while this fold's regions were visited; those
        // not already within a deeper one are directly within this one.
        let this = self.folds.len();
        for inner in &mut self.folds[within..] {
            inner.parent.get_or_insert(this);
        }
        self.folds.push(SolveFoldWorkers {
            owner,
            enclosing,
            operation,
            passes,
            work,
            completion,
            parent: None,
        });
    }
}

/// Map binders can prove the dynamic coordinates of a row or window. Static
/// spans were already checked at typed construction.
fn proven_view(
    entered: SolveIntegerIntervals<'_>,
    aggregate: SolveRegisterId,
    axes: &[SolveTensorViewAxis],
) -> bool {
    let extents = entered.program().register_types()[aggregate.index()].dimensions();
    axes.len() == extents.len()
        && axes.iter().zip(extents).all(|(axis, &length)| {
            let length = i64::from(length);
            let (register, upper) = match *axis {
                SolveTensorViewAxis::Index(index) => (index, length),
                SolveTensorViewAxis::Window { start, extent } => {
                    (start, length - i64::from(extent) + 1)
                }
                SolveTensorViewAxis::Span { .. } => return true,
            };
            entered
                .register(register)
                .is_some_and(|range| range.within(1, upper))
        })
}

/// The fault class and work of an operation's regions so far, joined with one
/// more region: a conditional runs one arm, so it costs its costliest arm;
/// any other operation runs every region.
fn join_regions(
    arms: bool,
    (class, cost): (FaultClass, u64),
    region: (FaultClass, u64),
) -> (FaultClass, u64) {
    let cost = if arms {
        cost.max(region.1)
    } else {
        cost.saturating_add(region.1)
    };
    (class.join(region.0), cost)
}

/// How the points of a loop whose operations have fault class `class` may
/// complete on independent workers; `None` when a point has an effect.
const fn completion(class: FaultClass) -> Option<SolveMapCompletion> {
    match class {
        FaultClass::CannotFault => Some(SolveMapCompletion::Infallible),
        FaultClass::MayFault(_) => Some(SolveMapCompletion::OrderedFault),
        FaultClass::HasEffect => None,
    }
}
