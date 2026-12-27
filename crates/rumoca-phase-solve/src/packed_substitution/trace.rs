//! Bounded trace of the checked Solve operations used in packed substitution.

mod assertions;
use assertions::DeferredAssertions;
mod control;
mod tensors;

use std::rc::Rc;

use rumoca_core::native_body::{NativeBody, PtxArithmetic};
use rumoca_core::{Span, flatten_coordinates, row_major_coordinates};
use rumoca_ir_solve::{
    CompactPatternLayout, MAX_UNROLLED_PASSES, SolveAssertionMessage, SolveAssignedStateId,
    SolveAssignedStateOperation, SolveBinaryOperator, SolveConversionOperator, SolveOperation,
    SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat, SolveReductionOperator,
    SolveRegisterId, SolveScalarType, SolveStorageClass, SolveTensorViewAxis, SolveUnaryOperator,
    SolveValueKind, TypedProgram,
};

use super::expression::{Cell, Expressions, Value};

type Assigned = Option<Rc<Value>>;

/// Availability and payload follow the same control-flow guard.
#[derive(Clone, PartialEq, Eq)]
pub(super) enum State {
    Known(Assigned),
    /// A decision tree over undecided tests; a read must follow one path
    /// the current assumptions decide.
    Guarded {
        test: Cell,
        when_true: Box<State>,
        when_false: Box<State>,
    },
}

impl State {
    fn resolve(&self, assumptions: &[(Cell, bool)]) -> Option<&Assigned> {
        match self {
            Self::Known(value) => Some(value),
            Self::Guarded {
                test,
                when_true,
                when_false,
            } => {
                let &(_, taken) = assumptions.iter().rev().find(|(fact, _)| fact == test)?;
                if taken { when_true } else { when_false }.resolve(assumptions)
            }
        }
    }

    fn join(test: Cell, yes: Self, no: Self) -> Option<Self> {
        if yes == no {
            return Some(yes);
        }
        Some(Self::Guarded {
            test,
            when_true: Box::new(yes),
            when_false: Box::new(no),
        })
    }

    /// The payload along every assigned path, selected by the tree's tests.
    /// An unassigned leaf contributes nothing: the caller has proven that
    /// execution reaches the read only when the payload is assigned.
    fn payload(
        &self,
        expressions: &mut Expressions,
        assumptions: &[(Cell, bool)],
    ) -> Option<Value> {
        match self {
            Self::Known(value) => value.as_deref().cloned(),
            Self::Guarded {
                test,
                when_true,
                when_false,
            } => match assumptions.iter().rev().find(|(fact, _)| fact == test) {
                Some(&(_, taken)) => {
                    if taken { when_true } else { when_false }.payload(expressions, assumptions)
                }
                None => match (
                    when_true.payload(expressions, assumptions),
                    when_false.payload(expressions, assumptions),
                ) {
                    (Some(yes), Some(no)) => expressions.select_value(*test, yes, no),
                    (Some(only), None) | (None, Some(only)) => Some(only),
                    (None, None) => None,
                },
            },
        }
    }

    /// Whether the payload is assigned, as one exact Boolean term: the
    /// tree's tests select between the leaves' known answers.
    fn presence(&self, expressions: &mut Expressions, assumptions: &[(Cell, bool)]) -> Cell {
        match self {
            Self::Known(value) => expressions.boolean(value.is_some()),
            Self::Guarded {
                test,
                when_true,
                when_false,
            } => match assumptions.iter().rev().find(|(fact, _)| fact == test) {
                Some(&(_, taken)) => {
                    if taken { when_true } else { when_false }.presence(expressions, assumptions)
                }
                None => {
                    let yes = when_true.presence(expressions, assumptions);
                    let no = when_false.presence(expressions, assumptions);
                    expressions.select(*test, yes, no).unwrap_or(yes)
                }
            },
        }
    }
}

#[cfg(test)]
#[test]
fn guarded_assignment_cannot_be_read_under_a_different_guard() {
    let state = State::join(10, State::Known(Some(Rc::new(vec![3]))), State::Known(None)).unwrap();
    assert_eq!(state.resolve(&[]), None);
    assert_eq!(state.resolve(&[(11, true)]), None);
    assert_eq!(state.resolve(&[(10, false)]), Some(&None));
    let value = state
        .resolve(&[(10, true)])
        .and_then(Option::as_deref)
        .unwrap();
    assert_eq!(value.as_slice(), &[3]);
}

pub(super) const MAX_TRACE_CELLS: usize = 528;

pub(super) struct Completed {
    pub(super) values: Vec<Value>,
    states: Vec<State>,
}

impl Completed {
    /// Results of a region that assigns no state.
    fn stateless(values: Vec<Value>) -> Self {
        Self {
            values,
            states: Vec::new(),
        }
    }
}

pub(super) struct Trace<'source> {
    table: &'source SolvePureCallTable,
    pub(super) expressions: Expressions,
    active: Vec<SolvePureCallOwnerId>,
    assumptions: Vec<(Cell, bool)>,
    max_cells: usize,
    max_passes: usize,
    real_format: SolveRealFormat,
    /// Whether Binary32 Real `+ - * /`, negation, `sqrt` and comparisons
    /// become symbolic terms. Only Binary64 `Real` terms are ever folded, so
    /// a Binary32 term keeps the operation the owner wrote; an ordered
    /// program proves equality only by building the identical term.
    real32_arithmetic: bool,
    /// Undecided assertions, recorded only by an expression trace.
    deferred: Option<DeferredAssertions>,
    pub(super) first_refusal: Option<Span>,
    /// The fold a pass-schedule trace stops at (SOLVE-C140).
    pub(super) probe: Option<super::pass_schedule::FoldProbe<'source>>,
    /// While a probed pass runs: every (overwritten, stored) cell pair of
    /// an element update, so an unchanged store still counts as a write.
    pub(super) stores: Option<Vec<(Cell, Cell)>>,
}

struct Frame<'source> {
    body: &'source TypedProgram,
    slots: Vec<Option<Value>>,
    registers: Vec<Option<Value>>,
    states: Vec<Option<State>>,
    state_inputs: Vec<State>,
    state_outputs: Vec<Option<State>>,
}

impl<'source> Frame<'source> {
    fn new(body: &'source TypedProgram, arguments: Vec<Value>, states: Vec<State>) -> Option<Self> {
        let mut inputs = arguments.into_iter();
        let mut slots = Vec::with_capacity(body.slots().len());
        for slot in body.slots() {
            if slot.storage() != SolveStorageClass::Input {
                slots.push(None);
                continue;
            }
            let value = inputs.next()?;
            if value.len() != slot.value_type().scalar_count() as usize {
                return None;
            }
            slots.push(Some(value));
        }
        if inputs.next().is_some() || states.len() != body.assigned_state_inputs().len() {
            return None;
        }
        Some(Self {
            body,
            slots,
            registers: vec![None; body.register_types().len()],
            states: vec![None; body.assigned_state_types().len()],
            state_inputs: states,
            state_outputs: vec![None; body.assigned_state_outputs().len()],
        })
    }

    fn value(&self, register: SolveRegisterId) -> Option<&[Cell]> {
        self.registers[register.index()].as_deref()
    }

    fn cell(&self, register: SolveRegisterId) -> Option<Cell> {
        let [cell] = self.value(register)? else {
            return None;
        };
        Some(*cell)
    }

    fn values(&self, registers: &[SolveRegisterId]) -> Option<Vec<Value>> {
        registers
            .iter()
            .map(|&id| Some(self.value(id)?.to_vec()))
            .collect()
    }

    fn completed(self) -> Option<Completed> {
        let outputs = self.body.slots().iter().zip(self.slots);
        Some(Completed {
            values: outputs
                .filter(|(slot, _)| slot.storage() == SolveStorageClass::Output)
                .map(|(_, value)| value)
                .collect::<Option<_>>()?,
            states: self.state_outputs.into_iter().collect::<Option<_>>()?,
        })
    }
}

impl<'source> Trace<'source> {
    pub(super) fn new(table: &'source SolvePureCallTable, work: usize) -> Self {
        Self {
            table,
            expressions: Expressions::new(work),
            active: Vec::new(),
            assumptions: Vec::new(),
            max_cells: MAX_TRACE_CELLS,
            max_passes: MAX_UNROLLED_PASSES,
            real_format: SolveRealFormat::Binary64,
            real32_arithmetic: false,
            deferred: None,
            first_refusal: None,
            probe: None,
            stores: None,
        }
    }

    pub(super) fn for_binary32_gather(table: &'source SolvePureCallTable, work: usize) -> Self {
        Self {
            real_format: SolveRealFormat::Binary32,
            ..Self::new(table, work)
        }
    }

    /// A literal-input trace in the table's own Real format and arithmetic,
    /// with the default cell and pass extents (`LiteralGather`).
    pub(super) fn in_table_format(table: &'source SolvePureCallTable, work: usize) -> Self {
        Self {
            real_format: table.arithmetic().real_format(),
            real32_arithmetic: true,
            ..Self::new(table, work)
        }
    }

    /// Counted loops stay compact in a square solve. The proof visits at
    /// most one pass per row, independently of the renderer's unroll limit.
    pub(super) fn for_square_solve(
        table: &'source SolvePureCallTable,
        work: usize,
        n: usize,
    ) -> Self {
        Self {
            max_passes: n.max(MAX_UNROLLED_PASSES),
            ..Self::for_expression(table, work, n * n)
        }
    }

    /// A checked ancestry layout supplies the finite array and sweep extents.
    /// The trace still debits each interpreted operation from its work budget.
    pub(super) fn for_ancestry(
        table: &'source SolvePureCallTable,
        work: usize,
        layout: &CompactPatternLayout,
    ) -> Self {
        Self {
            max_cells: layout.len().max(layout.rows() + 1),
            max_passes: layout.rows(),
            real_format: table.arithmetic().real_format(),
            real32_arithmetic: true,
            ..Self::new(table, work)
        }
    }

    /// A pass schedule (SOLVE-C140) evaluates a whole owner in the table's
    /// own Real format, holding arrays up to `max_cells` as separate terms.
    /// An assertion it cannot decide is recorded, never assumed, so a pass
    /// that records one is refused.
    pub(super) fn for_expression(
        table: &'source SolvePureCallTable,
        work: usize,
        max_cells: usize,
    ) -> Self {
        Self {
            max_cells,
            real_format: table.arithmetic().real_format(),
            real32_arithmetic: true,
            deferred: Some(DeferredAssertions::default()),
            ..Self::new(table, work)
        }
    }

    pub(super) fn owner(
        &mut self,
        owner: SolvePureCallOwnerId,
        values: Vec<Value>,
        states: Vec<State>,
    ) -> Option<Completed> {
        if self.active.len() >= 16 || self.active.contains(&owner) {
            return None;
        }
        let callable = self.table.owner(owner)?;
        self.active.push(owner);
        let result = self.run(callable.body(), values, states);
        self.active.pop();
        result
    }

    pub(super) fn owner_assuming(
        &mut self,
        owner: SolvePureCallOwnerId,
        values: Vec<Value>,
        guards: &[(Cell, bool)],
    ) -> Option<Completed> {
        let previous = self.assumptions.len();
        self.assumptions.extend_from_slice(guards);
        let result = self.owner(owner, values, Vec::new());
        self.assumptions.truncate(previous);
        result
    }

    pub(super) fn seeded_fold(
        &mut self,
        body: &'source TypedProgram,
        ordinal: usize,
        bindings: impl IntoIterator<Item = (SolveRegisterId, Value)>,
    ) -> Option<Vec<Value>> {
        let operation = body.operations().get(ordinal)?.operation();
        let SolveOperation::Fold {
            destinations,
            state_captures,
            ..
        } = operation
        else {
            return None;
        };
        if !state_captures.is_empty() {
            return None;
        }
        let mut frame = Frame {
            body,
            slots: Vec::new(),
            registers: vec![None; body.register_types().len()],
            states: Vec::new(),
            state_inputs: Vec::new(),
            state_outputs: Vec::new(),
        };
        for (register, value) in bindings {
            self.write(&mut frame, register, value)?;
        }
        self.control(&mut frame, operation)?;
        frame.values(destinations)
    }

    fn run(
        &mut self,
        body: &'source TypedProgram,
        values: Vec<Value>,
        states: Vec<State>,
    ) -> Option<Completed> {
        if body.arithmetic().real_format() != self.real_format
            || body
                .register_types()
                .iter()
                .any(|ty| ty.scalar_count() as usize > self.max_cells)
        {
            return None;
        }
        let mut frame = Frame::new(body, values, states)?;
        for issued in body.operations() {
            self.expressions.debit(1)?;
            if self.operation(&mut frame, issued.operation()).is_none() {
                self.first_refusal.get_or_insert(issued.provenance());
                return None;
            }
        }
        frame.completed()
    }

    fn write(
        &mut self,
        frame: &mut Frame<'_>,
        register: SolveRegisterId,
        value: Value,
    ) -> Option<()> {
        let expected = frame.body.register_types()[register.index()].scalar_count();
        if value.len() != expected as usize {
            return None;
        }
        frame.registers[register.index()] =
            Some(self.expressions.resolve(value, &self.assumptions)?);
        Some(())
    }

    fn publish(
        &mut self,
        frame: &mut Frame<'_>,
        destinations: &[SolveRegisterId],
        values: Vec<Value>,
    ) -> Option<()> {
        if destinations.len() != values.len() {
            return None;
        }
        destinations
            .iter()
            .zip(values)
            .try_for_each(|(&register, value)| self.write(frame, register, value))
    }

    fn operation(&mut self, frame: &mut Frame<'source>, op: &'source SolveOperation) -> Option<()> {
        use SolveOperation as O;
        match op {
            O::Load { destination, slot } => {
                let value = frame.slots[slot.index()].as_ref()?.clone();
                self.write(frame, *destination, value)
            }
            O::Store { slot, source } => {
                frame.slots[slot.index()] = Some(frame.value(*source)?.to_vec());
                Some(())
            }
            O::CheckAssertion {
                condition,
                captures,
                destinations,
                message,
                ..
            } if matches!(message, SolveAssertionMessage::NoCaptures)
                && captures.is_empty()
                && destinations.is_empty()
                && self.expressions.known_bool(frame.cell(*condition)?) == Some(true) =>
            {
                Some(())
            }
            O::CheckAssertion {
                condition,
                captures,
                destinations,
                message,
                message_outputs,
                predicate_output,
            } if matches!(message, SolveAssertionMessage::NoCaptures)
                && captures.is_empty()
                && destinations.is_empty()
                && message_outputs.is_empty()
                && self.defers_assertions() =>
            {
                self.defer_assertion(frame.cell(*condition)?, *predicate_output)
            }
            O::AssignedState { operation } => self.assigned(frame, operation),
            O::Map {
                domain,
                captures,
                destination,
                body,
            } => {
                let values = self.map_values(domain, frame.values(captures)?, body)?;
                self.write(frame, *destination, values)
            }
            O::Call { .. }
            | O::Fold { .. }
            | O::Conditional { .. }
            | O::AssignedConditional { .. } => self.control(frame, op),
            _ => {
                let (destination, value) = self.compute(frame, op)?;
                self.write(frame, destination, value)
            }
        }
    }

    fn compute(
        &mut self,
        frame: &Frame<'_>,
        op: &SolveOperation,
    ) -> Option<(SolveRegisterId, Value)> {
        use SolveOperation as O;
        let types = frame.body.register_types();
        let real32 = SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
        };
        let (destination, value) = match op {
            O::Constant { destination, value } => {
                let cell = match value.kind() {
                    SolveValueKind::Boolean(value) => self.expressions.boolean(value),
                    SolveValueKind::Integer(value) => self.expressions.integer(value),
                    SolveValueKind::Real64(bits) => self.expressions.real(bits),
                    SolveValueKind::Real32(bits) => self.expressions.real32(bits),
                };
                (*destination, vec![cell])
            }
            O::Native {
                body: NativeBody::Ptx(PtxArithmetic::ReciprocalSquareRoot),
                operands,
                destinations,
            } if self.real_format == SolveRealFormat::Binary32 && self.real32_arithmetic => {
                let ([arg], [dest]) = (operands.as_ref(), destinations.as_ref()) else {
                    return None;
                };
                (
                    *dest,
                    vec![self.expressions.reciprocal_sqrt32(frame.cell(*arg)?)],
                )
            }
            O::Native {
                body: NativeBody::FusedMultiplyAdd,
                operands,
                destinations,
            } if self.real_format == SolveRealFormat::Binary32 => {
                return self.fused_multiply_add(frame, operands, destinations);
            }
            O::Unary {
                destination,
                operator,
                operand,
            } if (self.real32_arithmetic || types[destination.index()].element_type() != real32)
                // Only a printed expression leaf consumes Real library terms.
                && (!matches!(types[destination.index()].element_type(), SolveScalarType::Real { .. })
                    || matches!(*operator, SolveUnaryOperator::Negate | SolveUnaryOperator::Sqrt)
                    || self.defers_assertions()) =>
            {
                let ty = types[destination.index()].element_type();
                let cells = frame
                    .value(*operand)?
                    .iter()
                    .map(|&value| self.expressions.unary(ty, *operator, value))
                    .collect::<Option<_>>()?;
                (*destination, cells)
            }
            O::Convert {
                destination,
                operator: SolveConversionOperator::IntegerToReal,
                operand,
            } => (*destination, self.convert_integer(frame, *operand)?),
            O::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                let test = frame.cell(*condition)?;
                let cells = paired(frame.value(*if_true)?, frame.value(*if_false)?, |a, b| {
                    self.expressions.select(test, a, b)
                })?;
                (*destination, cells)
            }
            _ => return self.arithmetic(frame, op),
        };
        Some((destination, value))
    }

    /// Elementwise Real and Integer arithmetic and comparison.
    fn arithmetic(
        &mut self,
        frame: &Frame<'_>,
        op: &SolveOperation,
    ) -> Option<(SolveRegisterId, Value)> {
        use SolveOperation as O;
        let types = frame.body.register_types();
        let real32 = SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
        };
        let (destination, value) = match op {
            O::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } if self.real32_arithmetic || types[destination.index()].element_type() != real32 => {
                let ty = types[destination.index()].element_type();
                let library = self.defers_assertions()
                    && matches!(ty, SolveScalarType::Real { .. })
                    && matches!(
                        operator,
                        SolveBinaryOperator::Min
                            | SolveBinaryOperator::Max
                            | SolveBinaryOperator::Atan2
                            | SolveBinaryOperator::Power
                    );
                let cells = paired(frame.value(*lhs)?, frame.value(*rhs)?, |a, b| {
                    self.expressions
                        .library_or_binary(library, ty, *operator, a, b)
                })?;
                (*destination, cells)
            }
            O::BroadcastBinary {
                destination,
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
            } if self.real32_arithmetic || types[destination.index()].element_type() != real32 => {
                let ty = types[destination.index()].element_type();
                let scalar = frame.cell(*scalar)?;
                let cells = frame
                    .value(*aggregate)?
                    .iter()
                    .map(|&element| {
                        let (a, b) = ordered(*scalar_on_lhs, scalar, element);
                        self.expressions.binary(ty, *operator, a, b)
                    })
                    .collect::<Option<_>>()?;
                (*destination, cells)
            }
            O::Scale {
                destination,
                aggregate,
                scalar,
            } if self.real32_arithmetic || types[destination.index()].element_type() != real32 => {
                let ty = types[destination.index()].element_type();
                if !matches!(ty, SolveScalarType::Real { .. }) {
                    return None;
                }
                let scalar = frame.cell(*scalar)?;
                let cells = frame
                    .value(*aggregate)?
                    .iter()
                    .map(|&element| {
                        self.expressions
                            .binary(ty, SolveBinaryOperator::Multiply, element, scalar)
                    })
                    .collect::<Option<_>>()?;
                (*destination, cells)
            }
            O::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } if self.real32_arithmetic || types[lhs.index()].element_type() != real32 => {
                let ty = types[lhs.index()].element_type();
                let symbolic = self.deferred.is_some();
                let cells = paired(frame.value(*lhs)?, frame.value(*rhs)?, |a, b| {
                    self.expressions
                        .compare_or_symbolic(symbolic, ty, *operator, a, b)
                })?;
                (*destination, cells)
            }
            _ => return self.tensor(frame, op),
        };
        Some((destination, value))
    }

    fn fused_multiply_add(
        &mut self,
        frame: &Frame<'_>,
        operands: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
    ) -> Option<(SolveRegisterId, Value)> {
        let ([lhs, rhs, addend], [destination]) = (operands, destinations) else {
            return None;
        };
        let value = self.expressions.fused_multiply_add32(
            frame.cell(*lhs)?,
            frame.cell(*rhs)?,
            frame.cell(*addend)?,
        );
        Some((*destination, vec![value]))
    }

    fn convert_integer(&mut self, frame: &Frame<'_>, operand: SolveRegisterId) -> Option<Value> {
        frame
            .value(operand)?
            .iter()
            .map(|&cell| {
                let value = self.expressions.known_integer(cell)?;
                Some(match self.real_format {
                    SolveRealFormat::Binary32 => self.expressions.real32((value as f32).to_bits()),
                    SolveRealFormat::Binary64 => self.expressions.real((value as f64).to_bits()),
                })
            })
            .collect()
    }

    fn tensor(
        &mut self,
        frame: &Frame<'_>,
        op: &SolveOperation,
    ) -> Option<(SolveRegisterId, Value)> {
        use SolveOperation as O;
        let types = frame.body.register_types();
        let (destination, value) = match op {
            O::Fill { destination, value } => (
                *destination,
                vec![frame.cell(*value)?; types[destination.index()].scalar_count() as usize],
            ),
            O::ConstructAggregate {
                destination,
                elements,
            } => {
                let mut cells = Vec::new();
                for &element in elements {
                    cells.extend_from_slice(frame.value(element)?);
                }
                (*destination, cells)
            }
            O::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                let offset = flatten_coordinates(types[aggregate.index()].dimensions(), indices)?;
                (*destination, vec![*frame.value(*aggregate)?.get(offset)?])
            }
            O::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => {
                let offset = self.dynamic_offset(frame, *aggregate, indices)?;
                (*destination, vec![*frame.value(*aggregate)?.get(offset)?])
            }
            O::ProjectView {
                destination,
                aggregate,
                axes,
            } => {
                let values = frame.value(*aggregate)?;
                let offsets = self.view_offsets(frame, *aggregate, *destination, axes)?;
                let cells = offsets
                    .iter()
                    .map(|&offset| values.get(offset).copied())
                    .collect::<Option<_>>()?;
                (*destination, cells)
            }
            O::MatrixMultiply {
                destination,
                lhs,
                rhs,
            } => (
                *destination,
                self.matrix_multiply(frame, *lhs, *rhs, *destination)?,
            ),
            O::Reduce {
                destination,
                operator,
                operand,
            } => {
                let ty = types[destination.index()].element_type();
                (
                    *destination,
                    vec![self.reduce(ty, *operator, frame.value(*operand)?)?],
                )
            }
            _ => return self.update(frame, op),
        };
        Some((destination, value))
    }

    /// An aggregate with some elements replaced; each overwritten element
    /// is recorded for a pass probe.
    fn update(
        &mut self,
        frame: &Frame<'_>,
        op: &SolveOperation,
    ) -> Option<(SolveRegisterId, Value)> {
        use SolveOperation as O;
        let types = frame.body.register_types();
        let (destination, value) = match op {
            O::UpdateSlice {
                destination,
                aggregate,
                value,
                origin,
            } => {
                let outer = types[aggregate.index()].dimensions();
                let inner = &types[value.index()];
                if origin.len() != outer.len() || inner.dimensions().len() != outer.len() {
                    return None;
                }
                let mut cells = frame.value(*aggregate)?.to_vec();
                let written = frame.value(*value)?;
                for (ordinal, &cell) in written.iter().enumerate() {
                    let relative = row_major_coordinates(inner.dimensions(), ordinal)?;
                    let coordinates = origin
                        .iter()
                        .zip(relative)
                        .map(|(&start, offset)| start.checked_add(offset))
                        .collect::<Option<Vec<_>>>()?;
                    let slot = cells.get_mut(flatten_coordinates(outer, &coordinates)?)?;
                    self.store(slot, cell);
                }
                (*destination, cells)
            }
            O::UpdateView {
                destination,
                aggregate,
                value,
                axes,
            } => {
                let offsets = self.view_offsets(frame, *aggregate, *value, axes)?;
                let mut cells = frame.value(*aggregate)?.to_vec();
                let written = frame.value(*value)?;
                if written.len() != offsets.len() {
                    return None;
                }
                for (&offset, &cell) in offsets.iter().zip(written) {
                    let slot = cells.get_mut(offset)?;
                    self.store(slot, cell);
                }
                (*destination, cells)
            }
            O::UpdateElement {
                destination,
                aggregate,
                indices,
                value,
            } => {
                let offset = self.dynamic_offset(frame, *aggregate, indices)?;
                let mut cells = frame.value(*aggregate)?.to_vec();
                let cell = frame.cell(*value)?;
                let slot = cells.get_mut(offset)?;
                self.store(slot, cell);
                (*destination, cells)
            }
            _ => return self.structural(frame, op),
        };
        Some((destination, value))
    }

    /// Overwrite one aggregate element, recording the store for a pass probe.
    fn store(&mut self, slot: &mut Cell, cell: Cell) {
        if let Some(stores) = &mut self.stores {
            stores.push((*slot, cell));
        }
        *slot = cell;
    }

    /// A Real reduction seeded with the first element and combined in
    /// source order, as the typed program evaluates it.
    fn reduce(
        &mut self,
        ty: SolveScalarType,
        operator: SolveReductionOperator,
        cells: &[Cell],
    ) -> Option<Cell> {
        use SolveReductionOperator as R;
        if !self.defers_assertions() || !matches!(ty, SolveScalarType::Real { .. }) {
            return None;
        }
        let (&first, rest) = cells.split_first()?;
        rest.iter().try_fold(first, |acc, &cell| match operator {
            R::Sum => self
                .expressions
                .binary(ty, SolveBinaryOperator::Add, acc, cell),
            R::Product => self
                .expressions
                .binary(ty, SolveBinaryOperator::Multiply, acc, cell),
            R::Minimum => self
                .expressions
                .real_extremum(SolveBinaryOperator::Min, acc, cell),
            R::Maximum => self
                .expressions
                .real_extremum(SolveBinaryOperator::Max, acc, cell),
            R::All => None,
        })
    }

    /// Each result element as `sum = 0; sum += lhs[i,k]*rhs[k,j]` in
    /// ascending `k`, every product and sum rounded separately.
    fn matrix_multiply(
        &mut self,
        frame: &Frame<'_>,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
        destination: SolveRegisterId,
    ) -> Option<Value> {
        let types = frame.body.register_types();
        let ty = types[destination.index()].element_type();
        if !matches!(ty, SolveScalarType::Real { .. })
            || (!self.real32_arithmetic
                && ty
                    != SolveScalarType::Real {
                        format: SolveRealFormat::Binary64,
                    })
        {
            return None;
        }
        let (a, b) = (
            types[lhs.index()].dimensions(),
            types[rhs.index()].dimensions(),
        );
        let (rows, inner) = match *a {
            [inner] => (1, inner as usize),
            [rows, inner] => (rows as usize, inner as usize),
            _ => return None,
        };
        let columns = match *b {
            [k] if k as usize == inner => 1,
            [k, columns] if k as usize == inner => columns as usize,
            _ => return None,
        };
        let (left, right) = (frame.value(lhs)?.to_vec(), frame.value(rhs)?.to_vec());
        let zero = match ty {
            SolveScalarType::Real {
                format: SolveRealFormat::Binary32,
            } => self.expressions.real32(0.0_f32.to_bits()),
            _ => self.expressions.real(0.0_f64.to_bits()),
        };
        let mut cells = Vec::with_capacity(rows * columns);
        for i in 0..rows {
            let row = left.get(i * inner..(i + 1) * inner)?;
            for j in 0..columns {
                let column = (0..inner)
                    .map(|k| right.get(k * columns + j).copied())
                    .collect::<Option<Vec<_>>>()?;
                cells.push(self.dot(ty, zero, row, &column)?);
            }
        }
        (cells.len() == types[destination.index()].scalar_count() as usize).then_some(cells)
    }

    /// `sum = zero; sum += row[k]*column[k]` in ascending `k`, every product
    /// and sum rounded separately.
    fn dot(
        &mut self,
        ty: SolveScalarType,
        zero: Cell,
        row: &[Cell],
        column: &[Cell],
    ) -> Option<Cell> {
        row.iter().zip(column).try_fold(zero, |sum, (&lhs, &rhs)| {
            let product = self
                .expressions
                .binary(ty, SolveBinaryOperator::Multiply, lhs, rhs)?;
            self.expressions
                .binary(ty, SolveBinaryOperator::Add, sum, product)
        })
    }

    /// Row-major offsets into `aggregate` of each element of the view whose
    /// shape `view` declares, in the view's own row-major order.
    fn view_offsets(
        &self,
        frame: &Frame<'_>,
        aggregate: SolveRegisterId,
        view: SolveRegisterId,
        axes: &[SolveTensorViewAxis],
    ) -> Option<Vec<usize>> {
        let types = frame.body.register_types();
        let input = types[aggregate.index()].dimensions();
        let output = &types[view.index()];
        if axes.len() != input.len() {
            return None;
        }
        let mut coordinates = Vec::with_capacity(axes.len());
        let mut offset_axes = Vec::new();
        for (axis, (&extent, selection)) in input.iter().zip(axes).enumerate() {
            let origin = match *selection {
                SolveTensorViewAxis::Index(register) => {
                    let index = self.expressions.known_integer(frame.cell(register)?)?;
                    let origin = u32::try_from(index.checked_sub(1)?).ok()?;
                    (origin < extent).then_some(origin)?
                }
                SolveTensorViewAxis::Span {
                    origin,
                    extent: count,
                } => {
                    (origin.checked_add(count)? <= extent).then_some(())?;
                    offset_axes.push((axis, origin));
                    origin
                }
                SolveTensorViewAxis::Window {
                    start,
                    extent: count,
                } => {
                    let start = self.expressions.known_integer(frame.cell(start)?)?;
                    let origin = u32::try_from(start.checked_sub(1)?).ok()?;
                    (origin.checked_add(count)? <= extent).then_some(())?;
                    offset_axes.push((axis, origin));
                    origin
                }
            };
            coordinates.push(origin);
        }
        (0..output.scalar_count() as usize)
            .map(|ordinal| {
                let relative = row_major_coordinates(output.dimensions(), ordinal)?;
                for (&(axis, origin), offset) in offset_axes.iter().zip(relative) {
                    coordinates[axis] = origin.checked_add(offset)?;
                }
                flatten_coordinates(input, &coordinates)
            })
            .collect()
    }

    /// Undecided presence as a term: `p1 && p2 && ...` built as selects.
    fn all_present(&mut self, frame: &Frame<'_>, sources: &[SolveAssignedStateId]) -> Option<Cell> {
        let mut all = self.expressions.boolean(true);
        for source in sources {
            let state = frame.states[source.index()].clone()?;
            let present = state.presence(&mut self.expressions, &self.assumptions);
            let no = self.expressions.boolean(false);
            all = self.expressions.select(all, present, no)?;
        }
        Some(all)
    }

    fn assigned(&mut self, frame: &mut Frame<'_>, op: &SolveAssignedStateOperation) -> Option<()> {
        use SolveAssignedStateOperation as A;
        match op {
            A::Absent { destination, .. } => {
                frame.states[destination.index()] = Some(State::Known(None));
            }
            A::Present {
                destination,
                source,
            } => {
                let value = Rc::new(frame.value(*source)?.to_vec());
                frame.states[destination.index()] = Some(State::Known(Some(value)));
            }
            A::Input { destination, input } => {
                frame.states[destination.index()] = Some(frame.state_inputs.get(*input)?.clone());
            }
            A::Output { output, source } => {
                frame.state_outputs[*output] = Some(frame.states[source.index()].as_ref()?.clone());
            }
            A::AllPresent {
                destination,
                sources,
            } => {
                let decided = sources.iter().try_fold(true, |present, source| {
                    let assigned = frame.states[source.index()]
                        .as_ref()?
                        .resolve(&self.assumptions)?
                        .is_some();
                    Some(present && assigned)
                });
                let cell = match decided {
                    Some(present) => self.expressions.boolean(present),
                    // An expression trace keeps undecided presence as a term.
                    None if self.defers_assertions() => self.all_present(frame, sources)?,
                    None => return None,
                };
                self.write(frame, *destination, vec![cell])?;
            }
            A::ProjectChecked {
                destination,
                source,
                ..
            } => {
                let state = frame.states[source.index()].clone()?;
                let cells = match state.resolve(&self.assumptions) {
                    Some(assigned) => assigned.as_ref()?.as_ref().clone(),
                    // The checked assertion before this projection stops the
                    // owner when the payload is absent; an expression trace
                    // checks it at run time, so only assigned leaves remain.
                    None if self.defers_assertions() => {
                        state.payload(&mut self.expressions, &self.assumptions)?
                    }
                    None => return None,
                };
                self.write(frame, *destination, cells)?;
            }
            _ => return None,
        }
        Some(())
    }

    fn dynamic_offset(
        &self,
        frame: &Frame<'_>,
        array: SolveRegisterId,
        indices: &[SolveRegisterId],
    ) -> Option<usize> {
        let coordinates = indices
            .iter()
            .map(|&index| {
                let value = self.expressions.known_integer(frame.cell(index)?)?;
                u32::try_from(value.checked_sub(1)?).ok()
            })
            .collect::<Option<Vec<_>>>()?;
        flatten_coordinates(
            frame.body.register_types()[array.index()].dimensions(),
            &coordinates,
        )
    }
}

fn paired(
    lhs: &[Cell],
    rhs: &[Cell],
    mut evaluate: impl FnMut(Cell, Cell) -> Option<Cell>,
) -> Option<Value> {
    if lhs.len() != rhs.len() {
        return None;
    }
    lhs.iter()
        .zip(rhs)
        .map(|(&lhs, &rhs)| evaluate(lhs, rhs))
        .collect()
}

/// The operands of a broadcast in source order.
fn ordered(scalar_on_lhs: bool, scalar: Cell, element: Cell) -> (Cell, Cell) {
    if scalar_on_lhs {
        (scalar, element)
    } else {
        (element, scalar)
    }
}
