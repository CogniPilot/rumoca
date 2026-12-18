//! Expression folding (#483 size pass): a register the C prints at its one
//! use instead of declaring and assigning a temporary.

use super::super::super::{
    SolveBinaryOperator, SolveConversionOperator, SolveOperation, SolveScalarType,
    SolveSpannedOperation, SolveUnaryOperator, SolveValueType,
};

use super::{ReadState, Reads, pointwise_destination};

/// The deepest expression an inlined register may expand to: deeper
/// definitions keep their temporary.
const INLINE_DEPTH: usize = 3;

/// The most arithmetic operators (`+`, `-`, `*`, negation, conversion) one
/// printed statement may hold once its operands are inlined, so every line
/// stays short enough to review; loads, constants and stores count nothing.
const INLINE_OPERATORS: usize = 4;

/// The typed operations and the register-use and placement facts they read.
pub(super) struct Inlining<'a> {
    pub issued: &'a [SolveSpannedOperation],
    pub register_types: &'a [SolveValueType],
    pub reads: &'a Reads,
    /// Whether a register is already served without a temporary (`alias_of`,
    /// `forward_to` or `same_as`).
    pub served: &'a dyn Fn(usize) -> bool,
    pub unread: &'a [ReadState],
}

/// The operators `operation` itself prints: none for a constant, load or store.
fn arithmetic(operation: &SolveOperation) -> usize {
    usize::from(!matches!(
        operation,
        SolveOperation::Constant { .. }
            | SolveOperation::Load { .. }
            | SolveOperation::Store { .. }
    ))
}

fn is_real_scalar(register_types: &[SolveValueType], register: usize) -> bool {
    register_types.get(register).is_some_and(|ty| {
        matches!(ty.element_type(), SolveScalarType::Real { .. }) && ty.dimensions().is_empty()
    })
}

/// A Real `+`, `-`, `*` or negation, a constant, a load or an Integer-to-Real
/// conversion: the operations an inlined register may be defined by, and the
/// only ones allowed between a definition and its use.
fn inline_pure(operation: &SolveOperation, register_types: &[SolveValueType]) -> bool {
    use SolveBinaryOperator as Binary;
    use SolveOperation as O;
    match operation {
        O::Constant { .. } | O::Load { .. } => true,
        O::Binary {
            destination,
            operator: Binary::Add | Binary::Subtract | Binary::Multiply,
            ..
        }
        | O::Unary {
            destination,
            operator: SolveUnaryOperator::Negate,
            ..
        } => is_real_scalar(register_types, destination.index()),
        O::Convert {
            operator: SolveConversionOperator::IntegerToReal,
            ..
        } => true,
        _ => false,
    }
}

/// An operation that may print an inlined operand: a Real binary, any unary,
/// a scalar store, or an Integer-to-Real conversion.
fn inline_consumer(operation: &SolveOperation, register_types: &[SolveValueType]) -> bool {
    use SolveOperation as O;
    match operation {
        O::Binary { destination, .. } => is_real_scalar(register_types, destination.index()),
        O::Unary { .. }
        | O::Store { .. }
        | O::Convert {
            operator: SolveConversionOperator::IntegerToReal,
            ..
        } => true,
        _ => false,
    }
}

/// Per register: the index of the operation that defines it, when the C
/// prints that definition at its one use. A register qualifies only when
/// - it is a Real scalar defined by Real `+`, `-`, `*`, negation, a
///   constant, a load or an Integer-to-Real conversion (the cast, and so its
///   rounding, stays in the expression);
/// - it occurs exactly once anywhere in its program, as an operand of a Real
///   binary, unary, scalar store or conversion in the same program;
/// - every operation between its definition and that use is itself one of
///   those pure kinds, so no store, call, check, raise or region moves past
///   it, and chained inlines stay barrier-free end to end;
/// - its definition carries the same provenance as its use, so the use's
///   trace comment is exact;
/// - it is read, and not already served without a temporary; and
/// - its expansion is at most [`INLINE_DEPTH`] levels deep, and its use's
///   statement, with every operand inlined so far, holds at most
///   [`INLINE_OPERATORS`] operators.
///
/// One indexed sweep: each operation's operands are collected once; a
/// single-use register's consumer is recorded during that sweep; and a prefix
/// count of barrier operations answers "barrier-free between definition and
/// use" in O(1).
pub(super) fn inlines(program: &Inlining<'_>) -> Box<[Option<usize>]> {
    inlines_counted(program, &mut 0)
}

/// [`inlines`], with `work` counting every operand visited.
fn inlines_counted(program: &Inlining<'_>, work: &mut usize) -> Box<[Option<usize>]> {
    let Inlining {
        issued,
        register_types,
        reads,
        served,
        unread,
    } = program;
    let count = register_types.len();
    let (uses, operand_lists) = (&reads.count, &reads.operands);
    let mut consumer_of = vec![None; count];
    for (index, operands) in operand_lists.iter().enumerate() {
        for operand in operands {
            *work += 1;
            consumer_of[*operand] = Some(index);
        }
    }
    let pure = |operation: &SolveOperation| inline_pure(operation, register_types);
    // barriers[i]: operations before index i that are not pure.
    let mut barriers = Vec::with_capacity(issued.len() + 1);
    barriers.push(0usize);
    for issued in *issued {
        let last = barriers[barriers.len() - 1];
        barriers.push(last + usize::from(!pure(issued.operation())));
    }
    let mut inline_of = vec![None; count];
    let mut depth = vec![0usize; count];
    // Per operation: its own operator plus those of the operands inlined into it.
    let mut operators: Vec<usize> = issued
        .iter()
        .map(|issued| arithmetic(issued.operation()))
        .collect();
    for (index, defining) in issued.iter().enumerate() {
        let operation = defining.operation();
        let defined = match operation {
            SolveOperation::Load { destination, .. } => Some(*destination),
            _ => pointwise_destination(operation),
        };
        let Some(defined) = defined.map(|register| register.index()) else {
            continue;
        };
        if !is_real_scalar(register_types, defined)
            || !pure(operation)
            || uses.get(defined) != Some(&1)
            || served(defined)
            || unread.get(defined) != Some(&ReadState::Read)
        {
            continue;
        }
        // The single use is in a later operation unless it is an assigned state.
        let Some(use_index) = consumer_of[defined].filter(|use_index| *use_index > index) else {
            continue;
        };
        let used = &issued[use_index];
        let barrier_free = barriers[use_index] == barriers[index + 1];
        *work += operand_lists[index].len();
        let operands_depth = operand_lists[index]
            .iter()
            .map(|register| depth[*register])
            .max()
            .unwrap_or(0);
        if inline_consumer(used.operation(), register_types)
            && barrier_free
            && defining.provenance() == used.provenance()
            && operands_depth < INLINE_DEPTH
            && operators[use_index] + operators[index] <= INLINE_OPERATORS
        {
            inline_of[defined] = Some(index);
            depth[defined] = operands_depth + 1;
            operators[use_index] += operators[index];
        }
    }
    inline_of.into_boxed_slice()
}

#[cfg(test)]
mod tests;
