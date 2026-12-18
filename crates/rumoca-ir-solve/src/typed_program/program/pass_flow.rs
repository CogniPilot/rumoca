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
//! pass, or provably never meets it: in the taken arm of a strict comparison
//! of a binder form with an Integer capture, every value of that form differs
//! from the capture, so `if i > k then y[i, :] := ...` never writes the row
//! `y[k, :]` every pass reads. The analysis walks the transition once,
//! tracking for each register whether it is a carried value, a carried array
//! with the pass's element written, an Integer whose form over the binders is
//! known (and which capture it equals or differs from), or anything else.
//! A read or write it cannot place disqualifies the loop; nothing is assumed.
//!
//! The exactness of the operations of one pass comes from the fault flow, which
//! analyses the body under the intervals of its binders.

use super::fault_flow::FaultFlow;
use super::{
    IndependentPasses, SolveCompareOperator, SolveConditionalArm, SolveIndexForm, SolveOperation,
    SolveProgramRegion, SolveRegisterId, SolveScalarType, SolveSlotId, SolveSpannedOperation,
    SolveStorageClass, SolveTensorViewAxis, SolveValueType, TypedProgram, invariant_guard,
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
            .map(|(index, operation)| {
                let exactness = faults.pass_lanes(index)?;
                independent(operation.operation(), faults.regions(index)).then(|| {
                    IndependentPasses::new(exactness, faults.classes()[index].is_prunable())
                })
            })
            .collect();
        Self { passes }
    }

    pub(super) fn passes(&self, operation: usize) -> Option<IndependentPasses> {
        self.passes.get(operation).copied().flatten()
    }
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
                && (continuation.is_none() || invariant_guard(operation).is_some())
                && regions.first().is_some_and(|faults| {
                    fold_is_independent(domain, (initial.len(), captures.len()), transition, faults)
                })
        }
        _ => false,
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
    /// The Integer scalar capture of the given ordinal: the same unknown
    /// value on every pass.
    Capture(usize),
    /// An Integer of the given binder form that differs, on every pass that
    /// reaches it, from capture `from`: it is reached only through the true
    /// arm of a [`Value::Guard`] on that form and capture.
    Apart { form: SolveIndexForm, from: usize },
    /// A Boolean that holds only when a value of binder form `form` differs
    /// from capture `from` (`form > from`, `form < from` or `form <> from`).
    Guard { form: SolveIndexForm, from: usize },
}

#[derive(Clone, Copy)]
struct Coordinate {
    form: SolveIndexForm,
    bounds: Option<(i64, i64)>,
    /// The capture this coordinate equals, or the capture it differs from.
    capture: Option<usize>,
    apart_from: Option<usize>,
}

impl Coordinate {
    fn literal(index: i64) -> Self {
        Self::of(SolveIndexForm::Invariant(Some(index)), Some((index, index)))
    }

    const fn of(form: SolveIndexForm, bounds: Option<(i64, i64)>) -> Self {
        Self {
            form,
            bounds,
            capture: None,
            apart_from: None,
        }
    }

    fn at(value: Value, bounds: Option<(i64, i64)>) -> Self {
        let (capture, apart_from) = match value {
            Value::Capture(capture) => (Some(capture), None),
            Value::Apart { from, .. } => (None, Some(from)),
            _ => (None, None),
        };
        Self {
            form: form_of(value),
            bounds,
            capture,
            apart_from,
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
                    Value::Capture(ordinal)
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
            O::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                self.consume(&[*condition], values)?;
                values[destination.index()] =
                    merge(values[if_true.index()], values[if_false.index()])?;
            }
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
            O::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            }
            | O::SelectElement {
                destination,
                aggregate,
                indices,
                ..
            } => {
                if let O::SelectElement { out_of_range, .. } = operation {
                    self.consume(&[*out_of_range], values)?;
                }
                self.read(values[aggregate.index()], || {
                    key_of(indices, values, frame.faults)
                });
                values[destination.index()] = plain_result(frame.program, *destination, false);
            }
            O::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                self.read(values[aggregate.index()], || {
                    indices
                        .iter()
                        .map(|index| Coordinate::literal(i64::from(*index) + 1))
                        .collect()
                });
                values[destination.index()] = plain_result(frame.program, *destination, false);
            }
            O::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => match guard(*operator, values[lhs.index()], values[rhs.index()]) {
                Some(guard) => values[destination.index()] = guard,
                None => self.generic(frame.program, operation, values)?,
            },
            O::AssignedConditional { .. } | O::AssignedState { .. } => return None,
            _ => self.generic(frame.program, operation, values)?,
        }
        Some(())
    }

    /// The values a conditional on `condition` binds. Under a
    /// [`Value::Guard`], every captured value of the guarded binder form
    /// enters the true arm apart from the guard's capture.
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
        let guarded: Vec<Value> = match condition {
            Value::Guard { form, from } => entered
                .iter()
                .map(|&value| {
                    if binder_form(value) == Some(form) {
                        Value::Apart { form, from }
                    } else {
                        value
                    }
                })
                .collect(),
            _ => entered.clone(),
        };
        let mut merged = arm(self, if_true, &guarded)?;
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
        program: &TypedProgram,
        operation: &SolveOperation,
        values: &mut [Value],
    ) -> Option<()> {
        let mut operands = Vec::new();
        operation.visit_input_registers(|register| operands.push(register));
        self.consume(&operands, values)?;
        if let Some((destination, form)) = integer_form(program, operation, &|register| {
            form_of(values[register.index()])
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
            | Value::Capture(_)
            | Value::Apart { .. }
            | Value::Guard { .. } => {}
        }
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
        Value::Capture(_) => SolveIndexForm::Invariant(None),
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
            SolveTensorViewAxis::Window { start, extent } => Coordinate::of(
                SolveIndexForm::Varying,
                faults.interval(start).and_then(|bound| {
                    Some((
                        bound.low(),
                        bound
                            .high()
                            .checked_add(i64::from(extent))?
                            .checked_sub(1)?,
                    ))
                }),
            ),
        })
        .collect()
}

/// Two accesses are independent across passes if one axis separates them:
/// their intervals are disjoint, or one coordinate is a capture the other is
/// apart from (it differs from that capture on every pass that reaches it).
/// Otherwise their addresses can be equal only in the same pass when, for
/// every binder, some axis holds that binder in the same affine form in both:
/// a nonzero scale makes equal coordinates there equal binders.
fn pass_local(write: &[Coordinate], other: &[Coordinate]) -> bool {
    let apart = |one: &Coordinate, two: &Coordinate| {
        one.apart_from.is_some() && one.apart_from == two.capture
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
/// Integer keeps a capture's identity or a guard's separation only when both
/// paths have it; a guard merged with another Boolean is plain.
fn merge(first: Value, second: Value) -> Option<Value> {
    if first == second {
        return Some(first);
    }
    let integer = |value| {
        matches!(
            value,
            Value::Index(_) | Value::Capture(_) | Value::Apart { .. }
        )
    };
    let plain = |value| matches!(value, Value::Plain | Value::Guard { .. });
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

/// The guard a comparison of `lhs` with `rhs` by `operator` is: a strict
/// comparison of a binder form with an Integer capture, in either order.
fn guard(operator: SolveCompareOperator, lhs: Value, rhs: Value) -> Option<Value> {
    if !separating(operator) {
        return None;
    }
    match (lhs, rhs) {
        (value, Value::Capture(from)) | (Value::Capture(from), value) => {
            binder_form(value).map(|form| Value::Guard { form, from })
        }
        _ => None,
    }
}

/// Comparisons that hold only when their operands differ.
const fn separating(operator: SolveCompareOperator) -> bool {
    matches!(
        operator,
        SolveCompareOperator::NotEqual | SolveCompareOperator::Less | SolveCompareOperator::Greater
    )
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
/// of the loop appears in some index, and every other index is invariant. A
/// binder may appear in several indices (a diagonal `A[i, i]`): each form has
/// a nonzero scale, so any one of them determines it.
fn determines_binders(key: &[Coordinate], binders: usize) -> bool {
    let mut seen = vec![false; binders];
    for form in key {
        match &form.form {
            SolveIndexForm::Invariant(_) => {}
            SolveIndexForm::Binder { ordinal, .. } => seen[*ordinal] = true,
            SolveIndexForm::Varying => return false,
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
