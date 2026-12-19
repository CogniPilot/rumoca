//! Fault classification and Integer intervals of one checked typed program
//! (SPEC_0040 SOLVE-C102).
//!
//! Each operation is classified once, when the program is constructed, from
//! its operator, its register types and the Integer intervals of its operands.
//! An interval starts from constants and from the checked finite bounds of the
//! binders of an enclosing loop, and every Integer operation extends it only
//! when the result stays inside the Integer domain of its destination; an
//! operation whose result is so bounded cannot fault. Every executor and every
//! pruning pass reads the stored classes, so "pure and cannot fault" has one
//! definition.

mod calls;

use super::{
    LaneExactness, SolveAssertionMessage, SolveBinaryOperator, SolveConditionalArm,
    SolveFiniteCheck, SolveOperation, SolveProgramRegion, SolveRegisterId, SolveScalarType,
    SolveSlot, SolveSlotAccess, SolveSpannedOperation, SolveStorageClass, SolveTensorViewAxis,
    SolveUnaryOperator, SolveValueType,
};
use crate::SolveRuntimeTensorOperation;
use crate::fault::{FaultClass, FaultKind};
use crate::typed_program::integer_interval::{SolveIntegerInterval, transfer_integer_intervals};
use rumoca_core::StructuredIndexBinder;

type Interval = Option<SolveIntegerInterval>;

/// The fault class of every operation of a program, in operation order.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub(super) struct FaultFlow {
    classes: Box<[FaultClass]>,
    lanes: Box<[LaneExactness]>,
    /// For a loop operation: the exactness of the operations of one pass.
    pass_lanes: Box<[Option<LaneExactness>]>,
    /// The Integer interval of each register, by register index.
    intervals: Box<[Interval]>,
    /// For each operation: the flows of its region bodies, analysed under
    /// the intervals of their captures and binders: a map one; a fold its
    /// transition, then its predicate when it has one; a conditional or an
    /// assigned conditional two, true then false; an assertion its message.
    regions: Box<[Box<[FaultFlow]>]>,
}

impl FaultFlow {
    /// Classify `operations`, whose `n`-th Input slot holds a value in
    /// `inputs[n]` (unbounded when absent).
    pub(super) fn of(
        operations: &[SolveSpannedOperation],
        register_types: &[SolveValueType],
        slots: &[SolveSlot],
        inputs: &[Interval],
    ) -> Self {
        Self::linked(operations, register_types, slots, inputs, None)
    }

    fn linked(
        operations: &[SolveSpannedOperation],
        register_types: &[SolveValueType],
        slots: &[SolveSlot],
        inputs: &[Interval],
        calls: Option<&crate::SolvePureCallTable>,
    ) -> Self {
        let mut flow = Analysis {
            calls,
            register_types,
            slots,
            intervals: vec![None; register_types.len()],
            slot_intervals: slot_intervals(slots, inputs),
        };
        let facts = operations
            .iter()
            .map(|operation| flow.classify(operation.operation()))
            .collect::<Vec<_>>();
        Self {
            classes: facts.iter().map(|facts| facts.class).collect(),
            lanes: facts.iter().map(|facts| facts.lanes).collect(),
            pass_lanes: facts.iter().map(|facts| facts.pass_lanes).collect(),
            regions: facts.into_iter().map(|facts| facts.regions).collect(),
            intervals: flow.intervals.into_boxed_slice(),
        }
    }

    pub(super) fn classes(&self) -> &[FaultClass] {
        &self.classes
    }

    /// The Integer interval of `register`, when one is proven.
    pub(super) fn interval(&self, register: SolveRegisterId) -> Interval {
        self.intervals.get(register.index()).copied().flatten()
    }

    /// The flows of the region bodies of `operation`, in region order (see
    /// [`FaultFlow::regions`]); empty for an operation without regions.
    pub(super) fn regions(&self, operation: usize) -> &[FaultFlow] {
        self.regions.get(operation).map_or(&[], |regions| regions)
    }

    /// The exactness of the operations of one pass of loop operation
    /// `operation`, analysed under the intervals of its binders and captures.
    pub(super) fn pass_lanes(&self, operation: usize) -> Option<LaneExactness> {
        self.pass_lanes.get(operation).copied().flatten()
    }

    /// The exactness of the whole program as a region.
    pub(super) fn region_lanes(&self) -> LaneExactness {
        self.lanes
            .iter()
            .fold(LaneExactness::Exact, |lanes, own| lanes.join(*own))
    }

    /// The class of the whole program as a region: its stores to its own
    /// Output slots are not effects.
    pub(super) fn region_class(
        &self,
        operations: &[SolveSpannedOperation],
        slots: &[SolveSlot],
    ) -> FaultClass {
        operations.iter().zip(&self.classes).fold(
            FaultClass::CannotFault,
            |class, (operation, own)| match operation.operation() {
                SolveOperation::Store { slot, .. }
                    if slots[slot.index()].storage() == SolveStorageClass::Output =>
                {
                    class
                }
                _ => class.join(*own),
            },
        )
    }
}

/// The Integer intervals one program's construction proved for its
/// registers, with the intervals of each region body as entered from it (see
/// [`super::TypedProgram::integer_intervals`]).
#[derive(Debug, Clone, Copy)]
pub struct SolveIntegerIntervals<'a> {
    pub(super) body: &'a super::TypedProgram,
    pub(super) flow: &'a FaultFlow,
}

impl<'a> SolveIntegerIntervals<'a> {
    /// The exact program or region whose entry facts this view carries.
    #[must_use]
    pub const fn program(self) -> &'a super::TypedProgram {
        self.body
    }

    /// The operation's fault class under the captures and binders on entry.
    #[must_use]
    pub fn fault_class(self, operation: usize) -> Option<FaultClass> {
        self.flow.classes().get(operation).copied()
    }

    /// Child regions paired with the construction facts at their entries.
    #[must_use]
    pub fn regions(self, operation: usize) -> Option<impl Iterator<Item = Self> + 'a> {
        let op = self.body.operations().get(operation)?.operation();
        let bodies = crate::typed_program::target_admission::regions(op);
        let flows = self.flow.regions(operation);
        (bodies.len() == flows.len()).then(move || {
            bodies
                .into_iter()
                .zip(flows)
                .map(|(body, flow)| Self { body, flow })
        })
    }

    /// Whether the passes of loop `operation` are independent (SOLVE-C104)
    /// under the captures and binders on entry. A loop nested in another's
    /// body is decided with the intervals its enclosing loops prove, which
    /// the program's own [`super::TypedProgram::independent_passes`] does
    /// not know; at the top of a program the two agree.
    #[must_use]
    pub fn independent_passes(self, operation: usize) -> Option<super::IndependentPasses> {
        let op = self.body.operations().get(operation)?.operation();
        super::pass_flow::passes(op, self.flow, operation)
    }

    /// The interval of `register`, when one is proven.
    #[must_use]
    pub fn register(self, register: SolveRegisterId) -> Option<SolveIntegerInterval> {
        self.flow.interval(register)
    }

    /// The interval of every register, in register order.
    pub fn registers(self) -> impl Iterator<Item = Option<SolveIntegerInterval>> + 'a {
        self.flow.intervals.iter().copied()
    }

    /// The zero-based axes guaranteed inside the tensor by this entered
    /// region. Each dynamic subscript is a one-based Modelica coordinate.
    #[must_use]
    pub fn proven_subscript_axes(self, index: usize) -> Vec<usize> {
        use SolveOperation as O;
        let program = self.body;
        let Some(operation) = program.operations().get(index) else {
            return vec![];
        };
        match operation.operation() {
            O::ProjectElementDynamic {
                aggregate, indices, ..
            }
            | O::UpdateElement {
                aggregate, indices, ..
            }
            | O::SelectElement {
                aggregate, indices, ..
            } => {
                let extents = program.register_types()[aggregate.index()].dimensions();
                indices
                    .iter()
                    .zip(extents)
                    .enumerate()
                    .filter_map(|(axis, (&register, &extent))| {
                        self.register(register)
                            .is_some_and(|bound| bound.within(1, i64::from(extent)))
                            .then_some(axis)
                    })
                    .collect()
            }
            _ => vec![],
        }
    }

    /// The intervals of region body `index` of operation `operation`, under
    /// the intervals of its captures and binders. A map has region 0; a fold
    /// its transition 0 and its predicate 1; an assigned conditional 0 for
    /// true and 1 for false; a conditional its regions in
    /// [`super::conditional_regions`] order (0 for true, `1 + 2k` and
    /// `2 + 2k` for the guard and body of arm `k`, last for `otherwise`); an
    /// assertion its message 0.
    #[must_use]
    pub fn region(self, operation: usize, index: usize) -> Option<Self> {
        let flow = self.flow.regions(operation).get(index)?;
        let op = self.body.operations().get(operation)?.operation();
        let body = *crate::typed_program::target_admission::regions(op).get(index)?;
        Some(Self { body, flow })
    }
}

fn slot_intervals(slots: &[SolveSlot], inputs: &[Interval]) -> Vec<Interval> {
    let mut next = inputs.iter().copied();
    slots
        .iter()
        .map(|slot| {
            (slot.storage() == SolveStorageClass::Input)
                .then(|| next.next().flatten())
                .flatten()
                .filter(|_| slot.access() == SolveSlotAccess::ReadOnly)
        })
        .collect()
}

/// What one operation contributes to the analysis of its program.
struct Facts {
    class: FaultClass,
    lanes: LaneExactness,
    pass_lanes: Option<LaneExactness>,
    regions: Box<[FaultFlow]>,
}

impl Facts {
    fn of(class: FaultClass, lanes: LaneExactness) -> Self {
        Self {
            class,
            lanes,
            pass_lanes: None,
            regions: Box::default(),
        }
    }
}

/// The class and the lane exactness of a region body.
struct RegionFacts {
    class: FaultClass,
    lanes: LaneExactness,
    flow: FaultFlow,
}

struct Analysis<'a> {
    calls: Option<&'a crate::SolvePureCallTable>,
    register_types: &'a [SolveValueType],
    slots: &'a [SolveSlot],
    intervals: Vec<Interval>,
    slot_intervals: Vec<Interval>,
}

impl Analysis<'_> {
    fn scalar(&self, register: SolveRegisterId) -> SolveScalarType {
        self.register_types[register.index()].element_type()
    }

    fn is_integer(&self, register: SolveRegisterId) -> bool {
        matches!(self.scalar(register), SolveScalarType::Integer(_))
    }

    fn is_scalar(&self, register: SolveRegisterId) -> bool {
        self.register_types[register.index()].scalar_count() == 1
    }

    /// Whether the operation touches an Integer register, so that its checked
    /// arithmetic can fail.
    fn touches_integer(&self, operation: &SolveOperation) -> bool {
        let mut integer = false;
        operation.visit_input_registers(|register| integer |= self.is_integer(register));
        operation.visit_output_registers(|register| integer |= self.is_integer(register));
        integer
    }

    fn classify(&mut self, operation: &SolveOperation) -> Facts {
        use SolveOperation as O;
        match operation {
            O::Map {
                domain,
                captures,
                body,
                ..
            } => {
                let region = self.region(0, captures, &domain.binders, body);
                Facts {
                    class: region.class,
                    lanes: LaneExactness::PassOrdered,
                    pass_lanes: Some(region.lanes),
                    regions: Box::new([region.flow]),
                }
            }
            O::Fold {
                domain,
                initial,
                captures,
                state_captures,
                continuation,
                transition,
                ..
            } => {
                let region = self.region(initial.len(), captures, &domain.binders, transition);
                // The early-exit predicate is entered like the transition.
                let predicate = continuation.as_deref().map(|predicate| {
                    self.region(initial.len(), captures, &domain.binders, predicate)
                });
                let class = match &predicate {
                    None if state_captures.is_empty() => region.class,
                    Some(predicate)
                        if state_captures.is_empty()
                            && region.class.is_prunable()
                            && predicate.class.is_prunable() =>
                    {
                        FaultClass::CannotFault
                    }
                    _ => FaultClass::HasEffect,
                };
                Facts {
                    class,
                    lanes: LaneExactness::PassOrdered,
                    pass_lanes: Some(region.lanes),
                    regions: std::iter::once(region.flow)
                        .chain(predicate.map(|facts| facts.flow))
                        .collect(),
                }
            }
            O::Conditional {
                captures,
                if_true,
                else_ifs,
                otherwise,
                ..
            } => self.conditional(captures, if_true, else_ifs, otherwise),
            _ => {
                let class = self.leaf_class(operation);
                let mut facts = Facts::of(class, self.leaf_lanes(operation, class));
                facts.regions = self.effect_regions(operation);
                facts
            }
        }
    }

    fn conditional(
        &self,
        captures: &[SolveRegisterId],
        if_true: &SolveProgramRegion,
        else_ifs: &[SolveConditionalArm],
        otherwise: &SolveProgramRegion,
    ) -> Facts {
        // `if_true` and the first guard are entered with this
        // execution's captures; a later region may read a value an
        // earlier guard rebound, whose intervals are not known here.
        let analysed = super::conditional_regions(if_true, else_ifs, otherwise)
            .enumerate()
            .map(|(position, region)| {
                if position <= 1 {
                    self.region(0, captures, &[], region)
                } else {
                    self.region(captures.len(), &[], &[], region)
                }
            })
            .collect::<Vec<_>>();
        let (class, lanes) = analysed.iter().skip(1).fold(
            (analysed[0].class, analysed[0].lanes),
            |(class, lanes), region| (class.join(region.class), lanes.join(region.lanes)),
        );
        let mut facts = Facts::of(class, lanes);
        facts.regions = analysed.into_iter().map(|region| region.flow).collect();
        facts
    }

    /// The bodies of an operation classified as a whole (an assigned
    /// conditional, an assertion's message), analysed only for the intervals
    /// they are entered with.
    fn effect_regions(&self, operation: &SolveOperation) -> Box<[FaultFlow]> {
        use SolveOperation as O;
        match operation {
            O::AssignedConditional { program } => [program.if_true(), program.if_false()]
                .into_iter()
                .map(|arm| self.region(0, program.captures(), &[], arm).flow)
                .collect(),
            O::CheckAssertion {
                captures,
                message: SolveAssertionMessage::Captures { program },
                ..
            } => Box::new([self.region(0, captures, &[], program).flow]),
            _ => Box::default(),
        }
    }

    /// The class of an operation that has no region of its own to analyse.
    fn leaf_class(&mut self, operation: &SolveOperation) -> FaultClass {
        use SolveOperation as O;
        self.transfer_call(operation);
        transfer_integer_intervals(
            operation,
            self.register_types,
            &mut self.intervals,
            &mut self.slot_intervals,
        );
        match operation {
            O::CheckFinite { .. } => FaultClass::MayFault(FaultKind::RealDomain),
            O::RuntimeTensor { tensor } => match tensor {
                SolveRuntimeTensorOperation::Fill { .. }
                | SolveRuntimeTensorOperation::Constrain { .. } => {
                    FaultClass::MayFault(FaultKind::TensorExtent)
                }
                SolveRuntimeTensorOperation::Size { .. }
                | SolveRuntimeTensorOperation::Index { .. }
                | SolveRuntimeTensorOperation::ProjectView { .. }
                | SolveRuntimeTensorOperation::UpdateElement { .. } => {
                    FaultClass::MayFault(FaultKind::IndexBounds)
                }
                SolveRuntimeTensorOperation::Sum { .. } => self.numeric(operation),
                SolveRuntimeTensorOperation::Publish { .. } => FaultClass::HasEffect,
            },
            O::Unary { destination, .. } | O::Binary { destination, .. } => {
                self.integer_scalar(operation, *destination)
            }
            O::Constant { .. } | O::Load { .. } | O::Select { .. } => FaultClass::CannotFault,
            O::Compare { .. }
            | O::Fill { .. }
            | O::ConstructAggregate { .. }
            | O::Concatenate { .. }
            | O::Transpose { .. }
            | O::Identity { .. }
            | O::Diagonal { .. }
            | O::ProjectElement { .. }
            | O::ProjectSlice { .. }
            | O::UpdateSlice { .. }
            | O::SelectElement { .. } => FaultClass::CannotFault,
            O::Convert { operator, .. } => {
                if *operator == super::SolveConversionOperator::IntegerToReal {
                    FaultClass::CannotFault
                } else {
                    FaultClass::MayFault(FaultKind::IntegerConversion)
                }
            }
            O::Scale { .. }
            | O::BroadcastBinary { .. }
            | O::MatrixMultiply { .. }
            | O::Cross { .. }
            | O::Reduce { .. } => self.numeric(operation),
            O::ProjectView { axes, .. } | O::UpdateView { axes, .. } => {
                if axes
                    .iter()
                    .all(|axis| matches!(axis, SolveTensorViewAxis::Span { .. }))
                {
                    FaultClass::CannotFault
                } else {
                    FaultClass::MayFault(FaultKind::IndexBounds)
                }
            }
            O::ProjectElementDynamic {
                aggregate, indices, ..
            }
            | O::UpdateElement {
                aggregate, indices, ..
            } => self.subscript(*aggregate, indices),
            O::Native {
                body: rumoca_core::native_body::NativeBody::FusedMultiplyAdd,
                ..
            } => FaultClass::CannotFault,
            O::LinearSolve { .. } => FaultClass::MayFault(FaultKind::SingularSystem),
            _ => FaultClass::HasEffect,
        }
    }

    /// A computed subscript cannot fault exactly when the interval of each
    /// index lies inside the extent it indexes (one-based coordinates).
    fn subscript(&self, aggregate: SolveRegisterId, indices: &[SolveRegisterId]) -> FaultClass {
        let extents = self.register_types[aggregate.index()].dimensions();
        let inside = extents.len() == indices.len()
            && indices.iter().zip(extents).all(|(index, extent)| {
                self.intervals[index.index()]
                    .is_some_and(|interval| interval.within(1, i64::from(*extent)))
            });
        if inside {
            FaultClass::CannotFault
        } else {
            FaultClass::MayFault(FaultKind::IndexBounds)
        }
    }

    /// Whether the lane form of `operation` computes, for each lane, what the
    /// operation computes for that lane's operands alone (SOLVE-C104).
    fn leaf_lanes(&self, operation: &SolveOperation, class: FaultClass) -> LaneExactness {
        use SolveOperation as O;
        let cannot_fault = class == FaultClass::CannotFault;
        let exact = match operation {
            O::Constant { .. } | O::Load { .. } => true,
            O::Store { slot, .. } => {
                self.slots[slot.index()].storage() == SolveStorageClass::Output
            }
            O::Compare { lhs, .. } => self.is_scalar(*lhs),
            O::Select { destination, .. } => self.is_scalar(*destination),
            O::Convert { operator, .. } => {
                *operator == super::SolveConversionOperator::IntegerToReal
            }
            O::Unary {
                destination,
                operator,
                operand,
            } => {
                cannot_fault
                    && self.is_scalar(*destination)
                    && lane_unary(*operator, self.scalar(*operand))
            }
            O::Binary {
                destination,
                operator,
                lhs,
                ..
            } => {
                cannot_fault
                    && self.is_scalar(*destination)
                    && lane_binary(*operator, self.scalar(*lhs))
            }
            O::ProjectElement { .. }
            | O::ProjectElementDynamic { .. }
            | O::SelectElement { .. }
            | O::UpdateElement { .. }
            | O::Native {
                body: rumoca_core::native_body::NativeBody::FusedMultiplyAdd,
                ..
            } => cannot_fault,
            _ => false,
        };
        if exact {
            LaneExactness::Exact
        } else {
            LaneExactness::PassOrdered
        }
    }

    /// A tensor operation is pure and total unless it computes with Integers.
    fn numeric(&self, operation: &SolveOperation) -> FaultClass {
        if self.touches_integer(operation) {
            FaultClass::MayFault(FaultKind::IntegerArithmetic)
        } else {
            FaultClass::CannotFault
        }
    }

    /// An Integer operation can fault unless the shared transfer proved its
    /// result fits the destination type.
    fn integer_scalar(
        &self,
        operation: &SolveOperation,
        destination: SolveRegisterId,
    ) -> FaultClass {
        if !self.touches_integer(operation) || self.intervals[destination.index()].is_some() {
            FaultClass::CannotFault
        } else {
            FaultClass::MayFault(FaultKind::IntegerArithmetic)
        }
    }

    /// The facts of a region body entered with `leading` unbounded inputs
    /// (the carried tuple of a fold), then `captures`, then `binders`.
    fn region(
        &self,
        leading: usize,
        captures: &[SolveRegisterId],
        binders: &[StructuredIndexBinder],
        region: &SolveProgramRegion,
    ) -> RegionFacts {
        let body = region.body();
        let inputs = region.inputs();
        let mut intervals = vec![None; leading];
        intervals.extend(
            captures
                .iter()
                .map(|register| self.intervals[register.index()]),
        );
        for (binder, input) in binders
            .iter()
            .zip(inputs.iter().skip(leading + captures.len()))
        {
            intervals.push(match input.element_type() {
                SolveScalarType::Integer(integer) => {
                    SolveIntegerInterval::span(integer, binder.lower, binder.upper)
                }
                _ => None,
            });
        }
        let flow = FaultFlow::linked(
            body.operations(),
            body.register_types(),
            body.slots(),
            &intervals,
            self.calls,
        );
        RegionFacts {
            class: flow.region_class(body.operations(), body.slots()),
            lanes: flow.region_lanes(),
            flow,
        }
    }
}

/// Whether the lane form of the unary `operator` over `scalar` is the
/// operation applied to each lane (SOLVE-C104).
fn lane_unary(operator: SolveUnaryOperator, scalar: SolveScalarType) -> bool {
    use SolveUnaryOperator as U;
    match scalar {
        SolveScalarType::Real { .. } => matches!(operator, U::Negate | U::Abs | U::Sqrt),
        SolveScalarType::Integer(_) => matches!(operator, U::Negate | U::Abs),
        SolveScalarType::Boolean => operator == U::Not,
    }
}

/// Whether the lane form of the binary `operator` over `scalar` is the
/// operation applied to each lane (SOLVE-C104).
fn lane_binary(operator: SolveBinaryOperator, scalar: SolveScalarType) -> bool {
    use SolveBinaryOperator as B;
    match scalar {
        SolveScalarType::Real { .. } => matches!(
            operator,
            B::Add | B::Subtract | B::Multiply | B::Divide | B::Min | B::Max
        ),
        SolveScalarType::Integer(_) => {
            matches!(
                operator,
                B::Add | B::Subtract | B::Multiply | B::Min | B::Max
            )
        }
        SolveScalarType::Boolean => matches!(operator, B::And | B::Or),
    }
}

/// Whether every `MappedPrimal` check of a map body is bounded by that map:
/// each one sits directly in the body, not in a nested region, and the
/// interval of its point register, computed from the binder spans alone,
/// lies in `0..point_count`. Captures are unbounded here, so a point that
/// depends on a capture is not proven and the map is refused.
pub(crate) fn mapped_points_bounded(
    region: &SolveProgramRegion,
    captures: usize,
    binders: &[StructuredIndexBinder],
) -> bool {
    let body = region.body();
    let mut inputs: Vec<Interval> = vec![None; captures];
    for (binder, input) in binders.iter().zip(region.inputs().iter().skip(captures)) {
        inputs.push(match input.element_type() {
            SolveScalarType::Integer(integer) => {
                SolveIntegerInterval::span(integer, binder.lower, binder.upper)
            }
            _ => None,
        });
    }
    let mut flow = Analysis {
        calls: None,
        register_types: body.register_types(),
        slots: body.slots(),
        intervals: vec![None; body.register_types().len()],
        slot_intervals: slot_intervals(body.slots(), &inputs),
    };
    // Each point's interval is read before its check, exactly as the
    // straight-line body defines it; the check itself defines nothing.
    body.operations().iter().all(|spanned| {
        let bounded = match spanned.operation() {
            SolveOperation::CheckFinite {
                check: SolveFiniteCheck::MappedPrimal { point_count, .. },
                point: Some(point),
                ..
            } => flow.intervals[point.index()]
                .is_some_and(|interval| interval.within(0, i64::from(*point_count) - 1)),
            SolveOperation::CheckFinite {
                check: SolveFiniteCheck::MappedPrimal { .. },
                ..
            } => false,
            operation => crate::typed_program::target_admission::regions(operation)
                .into_iter()
                .all(|child| !contains_mapped_check(child)),
        };
        flow.classify(spanned.operation());
        bounded
    })
}

fn contains_mapped_check(program: &crate::typed_program::TypedProgram) -> bool {
    program
        .operations()
        .iter()
        .any(|spanned| match spanned.operation() {
            SolveOperation::CheckFinite { check, .. } => {
                matches!(check, SolveFiniteCheck::MappedPrimal { .. })
            }
            operation => crate::typed_program::target_admission::regions(operation)
                .into_iter()
                .any(contains_mapped_check),
        })
}
