//! Independent passes of every loop of one checked typed program (SPEC_0040
//! SOLVE-C104).
//!
//! A loop has independent passes when its result does not depend on the order
//! in which its passes run. Each pass of a Map reads its captures and its
//! binders and writes its own element, so every Map qualifies. A Fold carries
//! a tuple from pass to pass, so it qualifies only when every carried value
//! passes through each pass unchanged except for arrays whose elements each
//! pass overwrites at an index that is a function of the pass's own binders
//! (the index tuple determines the binder tuple, so no two passes write the
//! same element), and every potentially overlapping access belongs to the same
//! pass, or provably never meets it: in the taken arm of a comparison of a
//! binder form with an affine form of an Integer capture, every value of the
//! binder form differs from the capture form, so `if i > k then y[i, :] := ...`
//! never writes the row `y[k, :]` every pass reads. A window whose start is a
//! binder form with a stride at least its extent covers different elements on
//! every pass, as a tile `M[(j - 1) * 32 + 1 : j * 32, ...]` does. The analysis
//! walks the transition once (a fold nested in it until its carried values
//! settle), tracking for each register whether it is a carried value, a
//! carried array with the pass's element written, an Integer whose form over
//! the binders is known (and which capture form it equals or differs from), or
//! anything else. A read or write it cannot place disqualifies the loop;
//! nothing is assumed.
//!
//! The exactness of the operations of one pass comes from the fault flow, which
//! analyses the body under the intervals of its binders and captures. The same
//! intervals decide comparisons: a comparison they decide has the same value on
//! every pass, so an early-exit test made of such comparisons and captures is
//! an invariant guard, tested once.

use super::fault_flow::FaultFlow;
use super::loop_flow::fixed_guard;
use super::{
    IndependentPasses, SolveCompareOperator, SolveConditionalArm, SolveIndexForm, SolveOperation,
    SolveProgramRegion, SolveRegisterId, SolveScalarType, SolveSlotId, SolveSpannedOperation,
    SolveStorageClass, SolveTensorViewAxis, SolveValueType, TypedProgram,
};
use crate::SolveValueKind;
use rumoca_core::StructuredIndexDomain;

/// The independent-passes property of each operation of one program.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub(super) struct PassFlow {
    passes: Box<[Option<IndependentPasses>]>,
}

impl PassFlow {
    pub(super) fn of(operations: &[SolveSpannedOperation], faults: &FaultFlow) -> Self {
        let passes = operations
            .iter()
            .enumerate()
            .map(|(index, operation)| passes(operation.operation(), faults, index))
            .collect();
        Self { passes }
    }

    pub(super) fn passes(&self, operation: usize) -> Option<IndependentPasses> {
        self.passes.get(operation).copied().flatten()
    }
}

/// The independent-passes property of loop `operation` at position `index` of
/// a program whose fault flow, as entered, is `faults`.
pub(super) fn passes(
    operation: &SolveOperation,
    faults: &FaultFlow,
    index: usize,
) -> Option<IndependentPasses> {
    let exactness = faults.pass_lanes(index)?;
    independent(operation, faults.regions(index))
        .then(|| IndependentPasses::new(exactness, faults.classes()[index].is_prunable()))
}

/// Whether the passes of loop `operation` are independent.
fn independent(operation: &SolveOperation, regions: &[FaultFlow]) -> bool {
    match operation {
        SolveOperation::Map { .. } => true,
        SolveOperation::Fold {
            domain,
            initial,
            captures,
            state_captures,
            transition,
            continuation,
            ..
        } => {
            state_captures.is_empty()
                && (continuation.is_none() || guard_is_fixed(operation, regions))
                && regions.first().is_some_and(|faults| {
                    fold_is_independent(domain, (initial.len(), captures.len()), transition, faults)
                })
        }
        _ => false,
    }
}

/// Whether the early-exit test of fold `operation` has the same value on every
/// pass: it reads only captures and constants, apart from comparisons that the
/// intervals of the test's region (`regions[1]`, as entered) decide.
fn guard_is_fixed(operation: &SolveOperation, regions: &[FaultFlow]) -> bool {
    let SolveOperation::Fold {
        continuation: Some(test),
        ..
    } = operation
    else {
        return false;
    };
    let Some(faults) = regions.get(1) else {
        return false;
    };
    let operations = test.body().operations();
    fixed_guard(operation, &|position| {
        operations
            .get(position)
            .is_some_and(|operation| decided(operation.operation(), faults))
    })
    .is_some()
}

/// Whether `operation` is a comparison of two Integers whose intervals give it
/// one value on every pass.
fn decided(operation: &SolveOperation, faults: &FaultFlow) -> bool {
    let SolveOperation::Compare {
        operator, lhs, rhs, ..
    } = operation
    else {
        return false;
    };
    let (Some(lhs), Some(rhs)) = (faults.interval(*lhs), faults.interval(*rhs)) else {
        return false;
    };
    let ((a, b), (c, d)) = ((lhs.low(), lhs.high()), (rhs.low(), rhs.high()));
    match operator {
        SolveCompareOperator::Less | SolveCompareOperator::GreaterEqual => b < c || a >= d,
        SolveCompareOperator::LessEqual | SolveCompareOperator::Greater => b <= c || a > d,
        SolveCompareOperator::Equal | SolveCompareOperator::NotEqual => {
            b < c || d < a || (a == b && b == c && c == d)
        }
    }
}

/// What a register holds, as far as the independence of passes is concerned.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Value {
    /// An Integer scalar with a known form over the binders.
    Index(SolveIndexForm),
    /// The carried value of the given ordinal, as the pass received it.
    Carried(usize),
    /// The carried array of the given ordinal with the pass's own element
    /// overwritten.
    Written(usize),
    /// Any value that is not a carried array or an Integer form.
    Plain,
    /// The Boolean constant `false`.
    False,
    /// An Integer that is an affine form of an Integer scalar capture: the
    /// same unknown value on every pass.
    Relative(Relative),
    /// An Integer of the given binder form whose difference from capture form
    /// `from` is, on every pass that reaches it, a nonzero multiple of `gap`:
    /// it is reached only through the true arm of a [`Value::Guard`] on that
    /// form and capture form, scaled since.
    Apart {
        form: SolveIndexForm,
        from: Relative,
        gap: i64,
    },
    /// A Boolean that holds only when a value of binder form `form` differs
    /// from capture form `from` (from `form > from`, `form >= from + 1`, ...).
    Guard {
        form: SolveIndexForm,
        from: Relative,
    },
}

/// `scale * capture + offset` for the Integer scalar capture of ordinal
/// `capture`, `scale` not zero.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Relative {
    capture: usize,
    scale: i64,
    offset: i64,
}

impl Relative {
    const fn capture(capture: usize) -> Self {
        Self {
            capture,
            scale: 1,
            offset: 0,
        }
    }

    fn plus(self, by: i64) -> Option<Self> {
        Some(Self {
            offset: self.offset.checked_add(by)?,
            ..self
        })
    }

    fn times(self, by: i64) -> Option<Self> {
        (by != 0).then_some(())?;
        Some(Self {
            capture: self.capture,
            scale: self.scale.checked_mul(by)?,
            offset: self.offset.checked_mul(by)?,
        })
    }
}

#[derive(Clone, Copy)]
struct Coordinate {
    form: SolveIndexForm,
    bounds: Option<(i64, i64)>,
    /// How many consecutive positions from the coordinate the access covers.
    extent: i64,
    /// The capture form this coordinate equals, or the capture form it
    /// differs from by a nonzero multiple of the gap.
    relative: Option<Relative>,
    apart: Option<(Relative, i64)>,
}

impl Coordinate {
    fn literal(index: i64) -> Self {
        Self::of(SolveIndexForm::Invariant(Some(index)), Some((index, index)))
    }

    const fn of(form: SolveIndexForm, bounds: Option<(i64, i64)>) -> Self {
        Self {
            form,
            bounds,
            extent: 1,
            relative: None,
            apart: None,
        }
    }

    fn at(value: Value, bounds: Option<(i64, i64)>) -> Self {
        Self::window(value, bounds, 1)
    }

    /// The `extent` positions from `start`. A binder form names the pass only
    /// when its stride is at least the extent, so windows of different passes
    /// never meet.
    fn window(start: Value, bounds: Option<(i64, i64)>, extent: i64) -> Self {
        let (relative, apart) = match start {
            Value::Relative(relative) => (Some(relative), None),
            Value::Apart { from, gap, .. } => (None, Some((from, gap))),
            _ => (None, None),
        };
        let form = match form_of(start) {
            SolveIndexForm::Binder { scale, .. }
                if scale.unsigned_abs() < extent.unsigned_abs() =>
            {
                SolveIndexForm::Varying
            }
            form => form,
        };
        Self {
            form,
            bounds,
            extent,
            relative,
            apart,
        }
    }
}

type Key = Box<[Coordinate]>;

/// The element accesses of carried arrays seen while walking one transition.
#[derive(Default)]
struct Accesses {
    writes: Vec<(usize, Key)>,
    reads: Vec<(usize, Key)>,
    /// Carried values used other than by element access or update.
    whole_reads: Vec<usize>,
}

/// The binding of one region body being walked: the value of each input and
/// the slot roles.
struct Frame<'a> {
    program: &'a TypedProgram,
    inputs: &'a [Value],
    faults: &'a FaultFlow,
}

fn fold_is_independent(
    domain: &StructuredIndexDomain,
    (carried, captures): (usize, usize),
    transition: &SolveProgramRegion,
    faults: &FaultFlow,
) -> bool {
    let mut inputs = Vec::new();
    inputs.extend((0..carried).map(Value::Carried));
    inputs.extend(
        transition.inputs()[carried..carried + captures]
            .iter()
            .enumerate()
            .map(|(ordinal, value_type)| {
                if is_integer_scalar(value_type) {
                    Value::Relative(Relative::capture(ordinal))
                } else {
                    Value::Plain
                }
            }),
    );
    inputs.extend(
        (0..domain.binders.len()).map(|ordinal| Value::Index(SolveIndexForm::binder(ordinal))),
    );
    let mut accesses = Accesses::default();
    let Some(outputs) = accesses.run(&Frame {
        program: transition.body(),
        inputs: &inputs,
        faults,
    }) else {
        return false;
    };
    outputs.len() == carried
        && outputs.iter().enumerate().all(|(ordinal, output)| {
            matches!(output, Value::Carried(k) | Value::Written(k) if *k == ordinal)
        })
        && (0..carried).all(|ordinal| accesses.disjoint(ordinal, domain.binders.len()))
}

fn is_integer_scalar(value_type: &SolveValueType) -> bool {
    value_type.dimensions().is_empty()
        && matches!(value_type.element_type(), SolveScalarType::Integer(_))
}

impl Accesses {
    /// Whether the passes of a loop over `binders` binders write carried array
    /// `ordinal` at pairwise distinct elements and read no element another
    /// pass writes.
    fn disjoint(&self, ordinal: usize, binders: usize) -> bool {
        let writes: Vec<_> = self
            .writes
            .iter()
            .filter(|(carried, _)| *carried == ordinal)
            .map(|(_, key)| key)
            .collect();
        if writes.is_empty() {
            return true;
        }
        !self.whole_reads.contains(&ordinal)
            && writes.iter().enumerate().all(|(index, write)| {
                determines_binders(write, binders)
                    && writes[..index].iter().all(|other| pass_local(write, other))
                    && self
                        .reads
                        .iter()
                        .filter(|(carried, _)| *carried == ordinal)
                        .all(|(_, read)| pass_local(write, read))
            })
    }

    /// Walk `frame`'s program, returning the value stored to each of its
    /// output slots, or `None` when an operation uses a carried value in a way
    /// that cannot be placed.
    fn run(&mut self, frame: &Frame) -> Option<Vec<Value>> {
        let program = frame.program;
        let mut values = vec![Value::Plain; program.register_types().len()];
        let mut outputs = vec![Value::Plain; count_slots(program, SolveStorageClass::Output)];
        for (index, operation) in program.operations().iter().enumerate() {
            self.step(
                frame,
                index,
                operation.operation(),
                (&mut values, &mut outputs),
            )?;
        }
        Some(outputs)
    }

    fn step(
        &mut self,
        frame: &Frame,
        position: usize,
        operation: &SolveOperation,
        (values, outputs): (&mut [Value], &mut [Value]),
    ) -> Option<()> {
        use SolveOperation as O;
        match operation {
            O::Load { destination, slot } => {
                values[destination.index()] = match role(frame.program, *slot) {
                    Some((SolveStorageClass::Input, ordinal)) => frame.inputs[ordinal],
                    _ => plain_result(frame.program, *destination, false),
                };
            }
            O::Store { slot, source } => {
                let (SolveStorageClass::Output, ordinal) = role(frame.program, *slot)? else {
                    return None;
                };
                outputs[ordinal] = values[source.index()];
            }
            O::Constant { destination, value }
                if value.kind() == SolveValueKind::Boolean(false) =>
            {
                values[destination.index()] = Value::False;
            }
            O::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                self.consume(&[*condition], values)?;
                values[destination.index()] = select(
                    values[condition.index()],
                    values[if_true.index()],
                    values[if_false.index()],
                )?;
            }
            O::Fold { .. } => self.nested(frame.faults.regions(position), operation, values)?,
            O::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => {
                self.consume(&[*condition], values)?;
                let entered = captures
                    .iter()
                    .map(|capture| values[capture.index()])
                    .collect();
                let merged = self.conditional(
                    values[condition.index()],
                    entered,
                    if_true,
                    else_ifs,
                    otherwise,
                    frame.faults.regions(position),
                )?;
                for (destination, value) in destinations.iter().zip(merged) {
                    values[destination.index()] = value;
                }
            }
            O::UpdateElement { .. } | O::UpdateView { .. } | O::ProjectView { .. } => {
                self.access(frame, operation, values)?;
            }
            O::ProjectElementDynamic { .. }
            | O::SelectElement { .. }
            | O::ProjectElement { .. } => self.element(frame, operation, values)?,
            O::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => match guard(*operator, values[lhs.index()], values[rhs.index()]) {
                Some(guard) => values[destination.index()] = guard,
                None => self.generic(frame, operation, values)?,
            },
            O::AssignedConditional { .. } | O::AssignedState { .. } => return None,
            _ => match affine(frame, operation, values) {
                Some((destination, value)) => values[destination.index()] = value,
                None => self.generic(frame, operation, values)?,
            },
        }
        Some(())
    }

    /// The carried values a fold nested in the transition leaves, walking its
    /// transition with the enclosing values until they settle. Its own binders
    /// are not the analysed loop's: their forms are unknown. When its early
    /// exit is a [`Value::Guard`], a pass runs only where the guard holds, so
    /// the guarded binder form enters the transition apart.
    fn nested(
        &mut self,
        regions: &[FaultFlow],
        operation: &SolveOperation,
        values: &mut [Value],
    ) -> Option<()> {
        let SolveOperation::Fold {
            domain,
            initial,
            captures,
            state_captures,
            destinations,
            transition,
            continuation,
        } = operation
        else {
            return None;
        };
        if !state_captures.is_empty() {
            return None;
        }
        let mut inputs: Vec<Value> = initial
            .iter()
            .chain(captures)
            .map(|register| values[register.index()])
            .collect();
        inputs.extend(std::iter::repeat_n(
            Value::Index(SolveIndexForm::Varying),
            domain.binders.len(),
        ));
        // Each round can only move a carried value up the merge order, which
        // has three levels (a form, an unknown Integer, plain or written).
        let mut settled = false;
        for _ in 0..4 {
            let entered = match continuation.as_deref() {
                Some(test) => {
                    let tested = self.run(&Frame {
                        program: test.body(),
                        inputs: &inputs,
                        faults: regions.get(1)?,
                    })?;
                    entered_under(*tested.first()?, &inputs)
                }
                None => inputs.clone(),
            };
            let passed = self.run(&Frame {
                program: transition.body(),
                inputs: &entered,
                faults: regions.first()?,
            })?;
            settled = true;
            for (input, output) in inputs.iter_mut().zip(passed).take(initial.len()) {
                let joined = merge(*input, output)?;
                settled &= joined == *input;
                *input = joined;
            }
            if settled {
                break;
            }
        }
        if !settled {
            return None;
        }
        for (destination, value) in destinations.iter().zip(inputs) {
            values[destination.index()] = value;
        }
        Some(())
    }

    /// The values a conditional on `condition` binds. Under a
    /// [`Value::Guard`], every captured value of the guarded binder form
    /// enters the true arm apart from the guard's capture form.
    fn conditional(
        &mut self,
        condition: Value,
        mut entered: Vec<Value>,
        if_true: &SolveProgramRegion,
        else_ifs: &[SolveConditionalArm],
        otherwise: &SolveProgramRegion,
        faults: &[FaultFlow],
    ) -> Option<Vec<Value>> {
        let mut faults = faults.iter();
        let mut arm = |this: &mut Self, region: &SolveProgramRegion, inputs: &[Value]| {
            this.run(&Frame {
                program: region.body(),
                inputs,
                faults: faults.next()?,
            })
        };
        let mut merged = arm(self, if_true, &entered_under(condition, &entered))?;
        let join = |merged: &mut Vec<Value>, results: Vec<Value>| {
            for (value, result) in merged.iter_mut().zip(results) {
                *value = merge(*value, result)?;
            }
            Some(())
        };
        // Each guard reads the tuple as it stands; its Boolean is
        // consumed like the condition, and each value it rebinds
        // replaces that position for every later region.
        for branch in else_ifs.iter() {
            let guard = arm(self, branch.guard(), &entered)?;
            let (taken, rebound) = guard.split_first()?;
            self.consume_value(*taken)?;
            for (&position, &value) in branch.rebinds().iter().zip(rebound) {
                *entered.get_mut(position)? = value;
            }
            let results = arm(self, branch.body(), &entered)?;
            join(&mut merged, results)?;
        }
        let results = arm(self, otherwise, &entered)?;
        join(&mut merged, results)?;
        Some(merged)
    }

    /// An operation this analysis does not place: it may use a carried value
    /// that no pass writes, and nothing else; its results are not carried.
    fn generic(
        &mut self,
        frame: &Frame,
        operation: &SolveOperation,
        values: &mut [Value],
    ) -> Option<()> {
        let program = frame.program;
        let mut operands = Vec::new();
        operation.visit_input_registers(|register| operands.push(register));
        self.consume(&operands, values)?;
        if let Some((destination, form)) = integer_form(program, operation, &|register| {
            known(frame, values, register).map_or_else(
                || form_of(values[register.index()]),
                |value| SolveIndexForm::Invariant(Some(value)),
            )
        }) {
            values[destination.index()] = Value::Index(form);
            return Some(());
        }
        let invariant = operands.iter().all(|register| {
            matches!(
                form_of(values[register.index()]),
                SolveIndexForm::Invariant(_)
            )
        });
        operation.visit_output_registers(|register| {
            values[register.index()] = plain_result(program, register, invariant);
        });
        Some(())
    }

    /// Use `registers` as whole values: a carried value used this way must be
    /// one no pass writes, which `disjoint` checks; a written one cannot be.
    fn consume(&mut self, registers: &[SolveRegisterId], values: &[Value]) -> Option<()> {
        for register in registers {
            self.consume_value(values[register.index()])?;
        }
        Some(())
    }

    fn consume_value(&mut self, value: Value) -> Option<()> {
        match value {
            Value::Carried(ordinal) => self.whole_reads.push(ordinal),
            Value::Written(_) => return None,
            Value::Index(_)
            | Value::Plain
            | Value::False
            | Value::Relative(_)
            | Value::Apart { .. }
            | Value::Guard { .. } => {}
        }
        Some(())
    }

    /// An element read: the element it covers is recorded against the
    /// carried array it reads.
    fn element(
        &mut self,
        frame: &Frame,
        operation: &SolveOperation,
        values: &mut [Value],
    ) -> Option<()> {
        let (destination, aggregate, key): (_, _, Key) = match operation {
            SolveOperation::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            }
            | SolveOperation::SelectElement {
                destination,
                aggregate,
                indices,
                ..
            } => (
                *destination,
                *aggregate,
                key_of(indices, values, frame.faults),
            ),
            SolveOperation::ProjectElement {
                destination,
                aggregate,
                indices,
            } => (
                *destination,
                *aggregate,
                indices
                    .iter()
                    .map(|index| Coordinate::literal(i64::from(*index) + 1))
                    .collect(),
            ),
            _ => return None,
        };
        if let SolveOperation::SelectElement { out_of_range, .. } = operation {
            self.consume(&[*out_of_range], values)?;
        }
        self.read(values[aggregate.index()], || key);
        values[destination.index()] = plain_result(frame.program, destination, false);
        Some(())
    }

    /// An element update, a view update or a view read: the elements it
    /// covers are recorded against the carried array it reads or writes.
    fn access(
        &mut self,
        frame: &Frame,
        operation: &SolveOperation,
        values: &mut [Value],
    ) -> Option<()> {
        match operation {
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => {
                let key = key_of(indices, values, frame.faults);
                values[destination.index()] = self.update(values, *aggregate, *value, key)?;
            }
            SolveOperation::UpdateView {
                destination,
                aggregate,
                value,
                axes,
            } => {
                let key = view_key(axes, values, frame.faults);
                values[destination.index()] = self.update(values, *aggregate, *value, key)?;
            }
            SolveOperation::ProjectView {
                destination,
                aggregate,
                axes,
            } => {
                self.read(values[aggregate.index()], || {
                    view_key(axes, values, frame.faults)
                });
                values[destination.index()] = plain_result(frame.program, *destination, false);
            }
            _ => return None,
        }
        Some(())
    }

    /// A functional update of `aggregate` at the elements `key` covers: a
    /// carried array becomes that array with the pass's elements written.
    fn update(
        &mut self,
        values: &[Value],
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        key: Key,
    ) -> Option<Value> {
        self.consume(&[value], values)?;
        Some(match values[aggregate.index()] {
            Value::Carried(ordinal) | Value::Written(ordinal) => {
                self.writes.push((ordinal, key));
                Value::Written(ordinal)
            }
            _ => Value::Plain,
        })
    }

    fn read(&mut self, aggregate: Value, key: impl FnOnce() -> Key) {
        if let Value::Carried(ordinal) | Value::Written(ordinal) = aggregate {
            self.reads.push((ordinal, key()));
        }
    }
}

/// The value of `if condition then if_true else if_false`. When `if_false` is
/// `false`, it holds only when both other operands do, so it keeps a guard
/// either one is.
fn select(condition: Value, if_true: Value, if_false: Value) -> Option<Value> {
    let guard = [condition, if_true]
        .into_iter()
        .find(|value| matches!(value, Value::Guard { .. }));
    match guard {
        Some(guard) if if_false == Value::False => Some(guard),
        _ => merge(if_true, if_false),
    }
}

/// The values a region entered only where `condition` holds receives: under a
/// [`Value::Guard`], every value of the guarded binder form is apart from the
/// guard's capture form.
fn entered_under(condition: Value, values: &[Value]) -> Vec<Value> {
    let Value::Guard { form, from } = condition else {
        return values.to_vec();
    };
    values
        .iter()
        .map(|&value| {
            if binder_form(value) == Some(form) {
                Value::Apart { form, from, gap: 1 }
            } else {
                value
            }
        })
        .collect()
}

/// The value of an Integer register on every pass, when it is known: a
/// literal form, or an interval of one value.
fn known(frame: &Frame, values: &[Value], register: SolveRegisterId) -> Option<i64> {
    match values[register.index()] {
        Value::Index(SolveIndexForm::Invariant(Some(value))) => Some(value),
        _ => bounds(frame.faults, register).and_then(|(low, high)| (low == high).then_some(low)),
    }
}

/// The capture form or apart binder form an Integer negation, or a sum,
/// difference or product with a known Integer, makes of a capture form or an
/// apart binder form. Both sides of an apart value move together, so their
/// difference stays a nonzero multiple of the gap, scaled by a product.
fn affine(
    frame: &Frame,
    operation: &SolveOperation,
    values: &[Value],
) -> Option<(SolveRegisterId, Value)> {
    use super::SolveBinaryOperator as B;
    use super::SolveUnaryOperator as U;
    // The map `x -> scale * x + offset` applied to the operand.
    let (destination, operand, scale, offset) = match operation {
        SolveOperation::Unary {
            destination,
            operator: U::Negate,
            operand,
        } => (*destination, *operand, -1, 0),
        SolveOperation::Binary {
            destination,
            operator,
            lhs,
            rhs,
        } => {
            let (operand, constant, operand_first) =
                match (known(frame, values, *lhs), known(frame, values, *rhs)) {
                    (None, Some(constant)) => (*lhs, constant, true),
                    (Some(constant), None) => (*rhs, constant, false),
                    _ => return None,
                };
            let (scale, offset) = match (operator, operand_first) {
                (B::Add, _) => (1, constant),
                (B::Subtract, true) => (1, constant.checked_neg()?),
                (B::Subtract, false) => (-1, constant),
                (B::Multiply, _) if constant != 0 => (constant, 0),
                _ => return None,
            };
            (*destination, operand, scale, offset)
        }
        _ => return None,
    };
    if !is_integer_scalar(&frame.program.register_types()[destination.index()]) {
        return None;
    }
    let map = |relative: Relative| relative.times(scale)?.plus(offset);
    let value = match values[operand.index()] {
        Value::Relative(relative) => Value::Relative(map(relative)?),
        Value::Apart { form, from, gap } => {
            let form = SolveIndexForm::binary(
                B::Add,
                SolveIndexForm::binary(B::Multiply, form, SolveIndexForm::Invariant(Some(scale))),
                SolveIndexForm::Invariant(Some(offset)),
            );
            matches!(form, SolveIndexForm::Binder { .. }).then_some(())?;
            Value::Apart {
                form,
                from: map(from)?,
                gap: gap.checked_mul(scale.checked_abs()?)?,
            }
        }
        _ => return None,
    };
    Some((destination, value))
}

/// The value of an Integer result that no rule places: invariant when every
/// operand was, else unknown; any other result is plain.
fn plain_result(program: &TypedProgram, register: SolveRegisterId, invariant: bool) -> Value {
    let value_type = &program.register_types()[register.index()];
    if is_integer_scalar(value_type) {
        Value::Index(if invariant {
            SolveIndexForm::Invariant(None)
        } else {
            SolveIndexForm::Varying
        })
    } else {
        Value::Plain
    }
}

fn form_of(value: Value) -> SolveIndexForm {
    match value {
        Value::Index(form) | Value::Apart { form, .. } => form,
        Value::Relative(_) => SolveIndexForm::Invariant(None),
        _ => SolveIndexForm::Varying,
    }
}

fn key_of(indices: &[SolveRegisterId], values: &[Value], faults: &FaultFlow) -> Key {
    indices
        .iter()
        .map(|index| Coordinate::at(values[index.index()], bounds(faults, *index)))
        .collect()
}

fn bounds(faults: &FaultFlow, register: SolveRegisterId) -> Option<(i64, i64)> {
    faults
        .interval(register)
        .map(|bound| (bound.low(), bound.high()))
}

/// The elements a tensor view covers, one coordinate per axis of the
/// aggregate. A runtime index is the coordinate its register holds. A static
/// span covers its one-based interval and is the same on every pass. A
/// window from a runtime start covers `extent` elements from it, so it is a
/// range that may move from pass to pass.
fn view_key(axes: &[SolveTensorViewAxis], values: &[Value], faults: &FaultFlow) -> Key {
    axes.iter()
        .map(|axis| match *axis {
            SolveTensorViewAxis::Index(index) => {
                Coordinate::at(values[index.index()], bounds(faults, index))
            }
            SolveTensorViewAxis::Span { origin, extent } => Coordinate::of(
                SolveIndexForm::Invariant(None),
                Some((i64::from(origin) + 1, i64::from(origin) + i64::from(extent))),
            ),
            SolveTensorViewAxis::Window { start, extent } => Coordinate::window(
                values[start.index()],
                faults.interval(start).and_then(|bound| {
                    Some((
                        bound.low(),
                        bound
                            .high()
                            .checked_add(i64::from(extent))?
                            .checked_sub(1)?,
                    ))
                }),
                i64::from(extent),
            ),
        })
        .collect()
}

/// Two accesses are independent across passes if one axis separates them:
/// their intervals are disjoint, or one coordinate is a capture form the
/// other is apart from by at least the extent of each (on every pass that
/// reaches it, the two starts differ by a nonzero multiple of a gap no
/// smaller than either extent). Otherwise their addresses can be equal only
/// in the same pass when, for every binder, some axis holds that binder in
/// the same affine form in both: a stride no smaller than either extent makes
/// meeting positions there equal binders.
fn pass_local(write: &[Coordinate], other: &[Coordinate]) -> bool {
    let apart = |one: &Coordinate, two: &Coordinate| {
        one.apart.is_some_and(|(from, gap)| {
            two.relative == Some(from) && gap >= one.extent.max(two.extent)
        })
    };
    write.len() == other.len()
        && (write.iter().zip(other).any(|(write, other)| {
            write
                .bounds
                .zip(other.bounds)
                .is_some_and(|((a, b), (c, d))| b < c || d < a)
                || apart(write, other)
                || apart(other, write)
        }) || write.iter().all(|coordinate| {
            let SolveIndexForm::Binder { ordinal, .. } = coordinate.form else {
                return true;
            };
            write.iter().zip(other).any(|(write, other)| {
                matches!(write.form, SolveIndexForm::Binder { ordinal: own, .. } if own == ordinal)
                    && write.form == other.form
            })
        }))
}

/// The value that is `first` on some paths and `second` on the others. An
/// Integer keeps a capture form or a guard's separation only when both paths
/// have it; a guard merged with another Boolean is plain.
fn merge(first: Value, second: Value) -> Option<Value> {
    if first == second {
        return Some(first);
    }
    let integer = |value| {
        matches!(
            value,
            Value::Index(_) | Value::Relative(_) | Value::Apart { .. }
        )
    };
    let plain = |value| matches!(value, Value::Plain | Value::False | Value::Guard { .. });
    Some(match (first, second) {
        _ if integer(first) && integer(second) => {
            Value::Index(SolveIndexForm::merge(form_of(first), form_of(second)))
        }
        _ if plain(first) && plain(second) => Value::Plain,
        (Value::Carried(a) | Value::Written(a), Value::Carried(b) | Value::Written(b))
            if a == b =>
        {
            Value::Written(a)
        }
        _ => return None,
    })
}

/// The guard a comparison of `lhs` with `rhs` by `operator` is: a comparison
/// of a binder form with a capture form, in either order, that holds only
/// when the two differ by some capture form. Integers differ by whole units,
/// so `form >= from` holds only when `form` differs from `from - 1`.
fn guard(operator: SolveCompareOperator, lhs: Value, rhs: Value) -> Option<Value> {
    use SolveCompareOperator as C;
    let (form, from, operator) = match (lhs, rhs) {
        (value, Value::Relative(from)) => (binder_form(value)?, from, operator),
        (Value::Relative(from), value) => (
            binder_form(value)?,
            from,
            match operator {
                C::Less => C::Greater,
                C::LessEqual => C::GreaterEqual,
                C::Greater => C::Less,
                C::GreaterEqual => C::LessEqual,
                other => other,
            },
        ),
        _ => return None,
    };
    let from = match operator {
        C::NotEqual | C::Less | C::Greater => from,
        C::GreaterEqual => from.plus(-1)?,
        C::LessEqual => from.plus(1)?,
        C::Equal => return None,
    };
    Some(Value::Guard { form, from })
}

/// The binder form of an Integer value, when it has one. Two values of the
/// same binder form are equal on every pass.
fn binder_form(value: Value) -> Option<SolveIndexForm> {
    match value {
        Value::Index(form) | Value::Apart { form, .. } => {
            matches!(form, SolveIndexForm::Binder { .. }).then_some(form)
        }
        _ => None,
    }
}

/// Whether an index tuple of forms determines the binder tuple: every binder
/// of the loop appears in some index. A binder may appear in several indices
/// (a diagonal `A[i, i]`): each form has a nonzero scale (a window's at least
/// its extent), so any one of them determines it. Its other indices may vary
/// within a pass, as the column of a tile a nested loop walks does: two
/// passes still differ at the binder's index, so they write different
/// elements.
fn determines_binders(key: &[Coordinate], binders: usize) -> bool {
    let mut seen = vec![false; binders];
    for form in key {
        if let SolveIndexForm::Binder { ordinal, .. } = form.form {
            seen[ordinal] = true;
        }
    }
    seen.iter().all(|seen| *seen)
}

/// The storage class and ordinal among its class of slot `slot`, for the
/// Input and Output slots a region interface declares.
pub(super) fn role(
    program: &TypedProgram,
    slot: SolveSlotId,
) -> Option<(SolveStorageClass, usize)> {
    let storage = program.slots().get(slot.index())?.storage();
    matches!(
        storage,
        SolveStorageClass::Input | SolveStorageClass::Output
    )
    .then(|| {
        let ordinal = program.slots()[..slot.index()]
            .iter()
            .filter(|earlier| earlier.storage() == storage)
            .count();
        (storage, ordinal)
    })
}

fn count_slots(program: &TypedProgram, storage: SolveStorageClass) -> usize {
    program
        .slots()
        .iter()
        .filter(|slot| slot.storage() == storage)
        .count()
}

/// The form of the Integer scalar `operation` computes, when it is a constant,
/// a negation or one of the arithmetic operators over Integer scalars.
fn integer_form(
    program: &TypedProgram,
    operation: &SolveOperation,
    form: &impl Fn(SolveRegisterId) -> SolveIndexForm,
) -> Option<(SolveRegisterId, SolveIndexForm)> {
    use super::SolveUnaryOperator as U;
    let integer =
        |register: SolveRegisterId| is_integer_scalar(&program.register_types()[register.index()]);
    match operation {
        SolveOperation::Constant { destination, value } => {
            let SolveValueKind::Integer(value) = value.kind() else {
                return None;
            };
            Some((*destination, SolveIndexForm::Invariant(Some(value))))
        }
        SolveOperation::Unary {
            destination,
            operator: U::Negate,
            operand,
        } if integer(*destination) => Some((*destination, form(*operand).negate())),
        SolveOperation::Binary {
            destination,
            operator,
            lhs,
            rhs,
        } if integer(*destination) => Some((
            *destination,
            SolveIndexForm::binary(*operator, form(*lhs), form(*rhs)),
        )),
        _ => None,
    }
}

/// The form of every register of `program` over the passes of a loop, given
/// the forms of its input slots in order. Registers no rule places are
/// `Varying` unless every operand was invariant.
#[must_use]
pub fn index_forms(program: &TypedProgram, inputs: &[SolveIndexForm]) -> Box<[SolveIndexForm]> {
    let mut forms = vec![SolveIndexForm::Varying; program.register_types().len()];
    for operation in program.operations() {
        let operation = operation.operation();
        if let SolveOperation::Load { destination, slot } = operation {
            if let Some((SolveStorageClass::Input, ordinal)) = role(program, *slot) {
                forms[destination.index()] = inputs[ordinal];
            }
            continue;
        }
        if let Some((destination, form)) =
            integer_form(program, operation, &|register| forms[register.index()])
        {
            forms[destination.index()] = form;
            continue;
        }
        let mut invariant = true;
        operation.visit_input_registers(|register| {
            invariant &= matches!(forms[register.index()], SolveIndexForm::Invariant(_));
        });
        if invariant {
            operation.visit_output_registers(|register| {
                forms[register.index()] = SolveIndexForm::Invariant(None);
            });
        }
    }
    forms.into_boxed_slice()
}
