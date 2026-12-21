//! Prove which fills every later read finds overwritten.
//!
//! A matrix filled and then handed to a row fold as its initial carry, where
//! each pass `row` writes every column of row `row` and the fold runs while
//! `row <= bound`, holds fill values only in the rows the fold never passes.
//! When its only reader is a call whose callee reads that argument only at
//! rows its own `row <= bound` fold passes, with the same bound register and
//! no more rows, no read can observe a fill value, and the fill is dead.
//! The printers omit it like any other dead operation.
//!
//! Only primal bodies are proved. A directional body's call names the same
//! owner but enters its directional body with expanded arguments, which the
//! primal read facts do not describe.

use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::marker::PhantomData;

use rumoca_ir_solve::{
    SolveCompareOperator as Compare, SolveConversionOperator as Conversion, SolveOperation as Op,
    SolvePureCallTable, SolveRegisterId as Register, SolveStorageClass as Storage,
    SolveTensorViewAxis as Axis, SolveVisitor, TypedProgram, fold_rows_through_capture,
    walk_typed_program,
};

#[cfg(test)]
mod tests;

/// Fill operations proved dead, by checked program and operation index.
pub struct PreparedCoveredFills<'table> {
    reads: Vec<Vec<Option<RowPrefix>>>,
    programs: BTreeMap<usize, BTreeSet<usize>>,
    source: PhantomData<&'table SolvePureCallTable>,
}

/// Every read of an aggregate input is at a row its fold passes, and that
/// fold runs `row = 1, 2, …` while `row <= bound` and `row <= rows`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct RowPrefix {
    bound: usize,
    rows: i64,
}

impl<'table> PreparedCoveredFills<'table> {
    pub fn for_table(table: &'table SolvePureCallTable) -> Self {
        let reads = table
            .owners()
            .iter()
            .map(|owner| row_prefix_reads(owner.body()))
            .collect();
        let mut plans = Self {
            reads,
            programs: BTreeMap::new(),
            source: PhantomData,
        };
        for owner in table.owners() {
            let Ok(()) = Collector(&mut plans).visit_typed_program(owner.body());
        }
        plans
    }

    /// The same callee facts, with the fills of one specialized body; none
    /// for a directional body.
    pub fn for_body(&self, body: &TypedProgram, directional: bool) -> Self {
        let mut plans = Self {
            reads: self.reads.clone(),
            programs: BTreeMap::new(),
            source: PhantomData,
        };
        if !directional {
            let Ok(()) = Collector(&mut plans).visit_typed_program(body);
        }
        plans
    }

    pub fn covers(&self, body: &TypedProgram, operation: usize) -> bool {
        self.programs
            .get(&std::ptr::from_ref(body).addr())
            .is_some_and(|fills| fills.contains(&operation))
    }
}

struct Collector<'plans, 'table>(&'plans mut PreparedCoveredFills<'table>);

impl SolveVisitor for Collector<'_, '_> {
    type Error = Infallible;

    fn visit_typed_program(&mut self, body: &TypedProgram) -> Result<(), Infallible> {
        let fills = covered_fills(body, &self.0.reads);
        if !fills.is_empty() {
            self.0
                .programs
                .insert(std::ptr::from_ref(body).addr(), fills);
        }
        walk_typed_program(self, body)
    }
}

/// Definitions and uses of every register of one body.
struct Flow<'a> {
    body: &'a TypedProgram,
    definitions: Vec<Vec<usize>>,
    uses: Vec<Vec<usize>>,
}

impl<'a> Flow<'a> {
    fn of(body: &'a TypedProgram) -> Self {
        let count = body.register_types().len();
        let mut flow = Self {
            body,
            definitions: vec![Vec::new(); count],
            uses: vec![Vec::new(); count],
        };
        for (index, issued) in body.operations().iter().enumerate() {
            let op = issued.operation();
            op.visit_input_registers(|register| flow.uses[register.index()].push(index));
            op.visit_output_registers(|register| {
                flow.definitions[register.index()].push(index);
            });
        }
        flow
    }

    fn op(&self, index: usize) -> &'a Op {
        self.body.operations()[index].operation()
    }

    /// The only operation that defines `register`.
    fn definition(&self, register: Register) -> Option<&'a Op> {
        self.defined(register.index())
    }

    fn defined(&self, register: usize) -> Option<&'a Op> {
        match self.definitions[register].as_slice() {
            [index] => Some(self.op(*index)),
            _ => None,
        }
    }

    /// The only operation that reads `register`, which reads it once.
    fn sole_use(&self, register: usize) -> Option<usize> {
        match self.uses[register].as_slice() {
            [index] => Some(*index),
            _ => None,
        }
    }

    /// The input ordinal `register` loads, if it is a load of an input.
    fn input(&self, register: Register) -> Option<usize> {
        self.loaded(register.index())
    }

    fn loaded(&self, register: usize) -> Option<usize> {
        let Op::Load { slot, .. } = self.defined(register)? else {
            return None;
        };
        input_ordinal(self.body, slot.index())
    }

    /// The registers loaded from any of `inputs`.
    fn loads_of(&self, inputs: &BTreeSet<usize>) -> BTreeSet<usize> {
        (0..self.definitions.len())
            .filter(|&register| {
                self.loaded(register)
                    .is_some_and(|input| inputs.contains(&input))
            })
            .collect()
    }

    /// The register stored to output `output`, if it is stored exactly once.
    fn stored(&self, output: usize) -> Option<Register> {
        let slot = nth_slot(self.body, Storage::Output, output)?;
        let mut stores =
            self.body
                .operations()
                .iter()
                .filter_map(|issued| match issued.operation() {
                    Op::Store { slot: s, source } if s.index() == slot => Some(*source),
                    _ => None,
                });
        let source = stores.next()?;
        stores.next().is_none().then_some(source)
    }

    /// Whether any operation stores to input `input`.
    fn writes_input(&self, input: usize) -> bool {
        let Some(slot) = nth_slot(self.body, Storage::Input, input) else {
            return true;
        };
        self.body.operations().iter().any(
            |issued| matches!(issued.operation(), Op::Store { slot: s, .. } if s.index() == slot),
        )
    }
}

fn nth_slot(body: &TypedProgram, storage: Storage, ordinal: usize) -> Option<usize> {
    body.slots()
        .iter()
        .enumerate()
        .filter(|(_, slot)| slot.storage() == storage)
        .nth(ordinal)
        .map(|(index, _)| index)
}

fn input_ordinal(body: &TypedProgram, slot: usize) -> Option<usize> {
    let slots = body.slots();
    (slots.get(slot)?.storage() == Storage::Input).then(|| {
        slots[..slot]
            .iter()
            .filter(|slot| slot.storage() == Storage::Input)
            .count()
    })
}

/// The positions of `registers` among an operation's region inputs that
/// start at `first`.
fn positions(captures: &[Register], registers: &BTreeSet<usize>, first: usize) -> BTreeSet<usize> {
    captures
        .iter()
        .enumerate()
        .filter(|(_, register)| registers.contains(&register.index()))
        .map(|(index, _)| first + index)
        .collect()
}

// ---------------------------------------------------------------------------
// Callee reads

/// For each aggregate input, whether every read of it is a row prefix read.
fn row_prefix_reads(body: &TypedProgram) -> Vec<Option<RowPrefix>> {
    let flow = Flow::of(body);
    let inputs = body
        .slots()
        .iter()
        .filter(|slot| slot.storage() == Storage::Input)
        .count();
    (0..inputs).map(|input| row_prefix(&flow, input)).collect()
}

fn row_prefix(flow: &Flow<'_>, input: usize) -> Option<RowPrefix> {
    let slot = nth_slot(flow.body, Storage::Input, input)?;
    if flow.body.slots()[slot].value_type().dimensions().len() != 2 || flow.writes_input(input) {
        return None;
    }
    let aggregates = flow.loads_of(&BTreeSet::from([input]));
    let mut found: Option<RowPrefix> = None;
    for &aggregate in &aggregates {
        for &index in &flow.uses[aggregate] {
            let prefix = row_fold_reads(flow, index, &aggregates)?;
            found = match found {
                None => Some(prefix),
                Some(seen) if seen.bound == prefix.bound => Some(RowPrefix {
                    bound: seen.bound,
                    rows: seen.rows.max(prefix.rows),
                }),
                Some(_) => return None,
            };
        }
    }
    found
}

/// A top-level use of the aggregate: a row fold that reads it only at its
/// own row, bounded by an input.
fn row_fold_reads(
    flow: &Flow<'_>,
    index: usize,
    aggregates: &BTreeSet<usize>,
) -> Option<RowPrefix> {
    let op = flow.op(index);
    let Op::Fold {
        domain,
        initial,
        captures,
        transition,
        continuation,
        ..
    } = op
    else {
        return None;
    };
    if initial.iter().any(|r| aggregates.contains(&r.index())) {
        return None;
    }
    let bound = flow.loaded(fold_rows_through_capture(op)?)?;
    let [axis] = domain.binders.as_slice() else {
        return None;
    };
    let first = initial.len();
    let read = positions(captures, aggregates, first);
    let row = BTreeSet::from([first + captures.len()]);
    let continuation_reads = continuation
        .as_ref()
        .is_some_and(|region| !reads_only_rows(region.body(), &read, &BTreeSet::new()));
    (!continuation_reads && reads_only_rows(transition.body(), &read, &row)).then_some(RowPrefix {
        bound,
        rows: axis.upper,
    })
}

/// Whether every read of the aggregate inputs `read` is an element or row
/// projection whose first index is one of the row inputs `row`.
fn reads_only_rows(body: &TypedProgram, read: &BTreeSet<usize>, row: &BTreeSet<usize>) -> bool {
    let flow = Flow::of(body);
    let aggregates = flow.loads_of(read);
    let rows = flow.loads_of(row);
    let reads = |register: &Register| aggregates.contains(&register.index());
    body.operations().iter().all(|issued| {
        let op = issued.operation();
        let mut touches = false;
        op.visit_input_registers(|register| touches |= reads(&register));
        !touches || reads_at_row(op, &aggregates, &rows)
    })
}

fn reads_at_row(op: &Op, aggregates: &BTreeSet<usize>, rows: &BTreeSet<usize>) -> bool {
    let is_aggregate = |register: &Register| aggregates.contains(&register.index());
    match op {
        Op::ProjectElementDynamic {
            aggregate, indices, ..
        } => {
            is_aggregate(aggregate)
                && indices.first().is_some_and(|i| rows.contains(&i.index()))
                && !indices.iter().any(is_aggregate)
        }
        Op::SelectElement {
            aggregate,
            indices,
            out_of_range,
            ..
        } => {
            is_aggregate(aggregate)
                && indices.first().is_some_and(|i| rows.contains(&i.index()))
                && !indices.iter().any(is_aggregate)
                && !is_aggregate(out_of_range)
        }
        Op::ProjectView {
            aggregate, axes, ..
        } => {
            is_aggregate(aggregate)
                && matches!(axes.first(), Some(Axis::Index(i)) if rows.contains(&i.index()))
        }
        Op::AssignedConditional { program } => {
            let read = positions(program.captures(), aggregates, 0);
            let row = positions(program.captures(), rows, 0);
            !is_aggregate(&program.condition())
                && reads_only_rows(program.if_true().body(), &read, &row)
                && reads_only_rows(program.if_false().body(), &read, &row)
        }
        Op::Conditional {
            condition,
            captures,
            if_true,
            else_ifs,
            otherwise,
            ..
        } => {
            let read = positions(captures, aggregates, 0);
            let row = positions(captures, rows, 0);
            !is_aggregate(condition)
                && else_ifs.is_empty()
                && reads_only_rows(if_true.body(), &read, &row)
                && reads_only_rows(otherwise.body(), &read, &row)
        }
        Op::Map { captures, body, .. } => reads_only_rows(
            body.body(),
            &positions(captures, aggregates, 0),
            &positions(captures, rows, 0),
        ),
        // Assigned states enter a region through their own operations, not
        // its input slots, so they leave the capture positions unchanged.
        Op::Fold {
            initial,
            captures,
            transition,
            continuation,
            ..
        } => {
            let first = initial.len();
            let read = positions(captures, aggregates, first);
            let row = positions(captures, rows, first);
            !initial.iter().any(is_aggregate)
                && reads_only_rows(transition.body(), &read, &row)
                && continuation
                    .as_ref()
                    .is_none_or(|region| reads_only_rows(region.body(), &read, &row))
        }
        _ => false,
    }
}

// ---------------------------------------------------------------------------
// Producers

fn covered_fills(body: &TypedProgram, reads: &[Vec<Option<RowPrefix>>]) -> BTreeSet<usize> {
    let mut fills = BTreeSet::new();
    if !body
        .operations()
        .iter()
        .any(|issued| matches!(issued.operation(), Op::Fill { .. }))
    {
        return fills;
    }
    let flow = Flow::of(body);
    for (index, issued) in body.operations().iter().enumerate() {
        let op = issued.operation();
        let Op::Fold {
            domain,
            initial,
            captures,
            state_captures,
            destinations,
            transition,
            ..
        } = op
        else {
            continue;
        };
        let Some(bound) = fold_rows_through_capture(op) else {
            continue;
        };
        let [axis] = domain.binders.as_slice() else {
            continue;
        };
        if !state_captures.is_empty() || flow.definitions[bound].len() != 1 {
            continue;
        }
        let rows = Rows {
            carries: initial.len(),
            captures,
            bound,
        };
        for (carry, start) in initial.iter().enumerate() {
            let Some(dead) = fill_definition(&flow, *start, index) else {
                continue;
            };
            let dimensions = body.register_types()[start.index()].dimensions();
            let [_, columns] = dimensions else {
                continue;
            };
            if rows.writes_every_column(transition.body(), carry, i64::from(*columns))
                && read_at_passed_rows(&flow, destinations[carry], bound, axis.upper, reads)
            {
                fills.extend(dead);
            }
        }
    }
    fills
}

/// The fill that defines `start`, read only by the fold `fold`, and the
/// conversion that widens it, if any: the operations that become dead.
fn fill_definition(flow: &Flow<'_>, start: Register, fold: usize) -> Option<Vec<usize>> {
    let [definition] = flow.definitions[start.index()].as_slice() else {
        return None;
    };
    if flow.sole_use(start.index()) != Some(fold) {
        return None;
    }
    match flow.op(*definition) {
        Op::Fill { .. } => Some(vec![*definition]),
        Op::Convert {
            operator: Conversion::IntegerToReal,
            operand,
            ..
        } => {
            let [fill] = flow.definitions[operand.index()].as_slice() else {
                return None;
            };
            (matches!(flow.op(*fill), Op::Fill { .. })
                && flow.sole_use(operand.index()) == Some(*definition))
            .then(|| vec![*fill, *definition])
        }
        _ => None,
    }
}

/// The only reader of the fold's result is a call whose callee reads that
/// argument only at rows its `row <= bound` fold passes, with the same bound
/// register as an argument and no more rows than this fold passes.
fn read_at_passed_rows(
    flow: &Flow<'_>,
    result: Register,
    bound: usize,
    rows: i64,
    reads: &[Vec<Option<RowPrefix>>],
) -> bool {
    if flow.definitions[result.index()].len() != 1 {
        return false;
    }
    let Some(index) = flow.sole_use(result.index()) else {
        return false;
    };
    let Op::Call {
        owner, arguments, ..
    } = flow.op(index)
    else {
        return false;
    };
    let Some(owner_reads) = reads
        .get(owner.index() as usize)
        .filter(|inputs| inputs.len() == arguments.len())
    else {
        return false;
    };
    let Some(argument) = arguments.iter().position(|r| *r == result) else {
        return false;
    };
    owner_reads
        .get(argument)
        .copied()
        .flatten()
        .is_some_and(|prefix| {
            prefix.rows <= rows
                && arguments
                    .get(prefix.bound)
                    .is_some_and(|r| r.index() == bound)
        })
}

/// A row fold's interface: its carries, its captures, and the enclosing
/// register its continuation bounds the row by.
struct Rows<'a> {
    carries: usize,
    captures: &'a [Register],
    bound: usize,
}

impl Rows<'_> {
    fn binder(&self) -> usize {
        self.carries + self.captures.len()
    }

    /// Each pass stores, as carry `carry`, the incoming carry with every
    /// column of row `row` replaced, through a column fold over the whole
    /// axis that reads nothing of the carry.
    fn writes_every_column(&self, body: &TypedProgram, carry: usize, columns: i64) -> bool {
        let flow = Flow::of(body);
        let Some(stored) = flow.stored(carry) else {
            return false;
        };
        let incoming = flow.loads_of(&BTreeSet::from([carry]));
        let [incoming] = incoming.iter().copied().collect::<Vec<_>>()[..] else {
            return false;
        };
        let Some(index) = flow.sole_use(incoming) else {
            return false;
        };
        let op = flow.op(index);
        let Op::Fold {
            domain,
            initial,
            captures,
            state_captures,
            destinations,
            transition,
            continuation,
        } = op
        else {
            return false;
        };
        let Some(inner) = initial.iter().position(|r| r.index() == incoming) else {
            return false;
        };
        let [axis] = domain.binders.as_slice() else {
            return false;
        };
        let row = positions(
            captures,
            &flow.loads_of(&BTreeSet::from([self.binder()])),
            initial.len(),
        );
        state_captures.is_empty()
            && destinations[inner] == stored
            && flow.definitions[stored.index()] == [index]
            && (axis.lower, axis.step, axis.upper) == (1, 1, columns)
            && continuation.as_ref().is_none_or(|region| {
                self.passes_while_row_in_bound(&flow, region.body(), initial.len(), captures)
            })
            && updates_row_column(
                transition.body(),
                inner,
                &row,
                initial.len() + captures.len(),
            )
    }

    /// The column fold's continuation is a capture this pass computed as
    /// `row <= bound`, which the row fold's own continuation has proved.
    fn passes_while_row_in_bound(
        &self,
        outer: &Flow<'_>,
        body: &TypedProgram,
        carries: usize,
        captures: &[Register],
    ) -> bool {
        let flow = Flow::of(body);
        let Some(result) = flow.stored(0) else {
            return false;
        };
        let Some(input) = flow.input(result) else {
            return false;
        };
        let Some(test) = input.checked_sub(carries).and_then(|i| captures.get(i)) else {
            return false;
        };
        let Some(Op::Compare {
            operator: Compare::LessEqual,
            lhs,
            rhs,
            ..
        }) = outer.definition(*test)
        else {
            return false;
        };
        let bound = outer
            .input(*rhs)
            .and_then(|i| i.checked_sub(self.carries))
            .and_then(|i| self.captures.get(i));
        outer.input(*lhs) == Some(self.binder()) && bound.is_some_and(|r| r.index() == self.bound)
    }
}

/// The column pass stores, as carry `carry`, one unconditional update of the
/// incoming carry at `[row, column]`, and reads the carry nowhere else.
fn updates_row_column(
    body: &TypedProgram,
    carry: usize,
    row: &BTreeSet<usize>,
    column: usize,
) -> bool {
    let flow = Flow::of(body);
    let Some(stored) = flow.stored(carry) else {
        return false;
    };
    let incoming = flow.loads_of(&BTreeSet::from([carry]));
    let [incoming] = incoming.iter().copied().collect::<Vec<_>>()[..] else {
        return false;
    };
    let Some(Op::UpdateElement {
        aggregate,
        value,
        indices,
        ..
    }) = flow.definition(stored)
    else {
        return false;
    };
    let [first, second] = indices.as_ref() else {
        return false;
    };
    aggregate.index() == incoming
        && flow.uses[incoming].len() == 1
        && *value != *aggregate
        && flow.input(*first).is_some_and(|input| row.contains(&input))
        && flow.input(*second) == Some(column)
}
