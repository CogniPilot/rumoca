//! Widen uniform Integer tensors after projecting the caller's output demand.

use rumoca_ir_solve::{
    SolveConversionOperator, SolveLiveness, SolveOperation, TypedProgram, visit_demanded_reads,
};

/// Extend the checked whole-body fill plan for a host body that uses these
/// exact live operations and omits the issued unused conditional captures.
pub fn demanded_fills(body: &TypedProgram, live: &SolveLiveness) -> Option<Vec<usize>> {
    let original = body.print_plan().converted_fills();
    let mut candidates = vec![None; body.register_types().len()];
    for (index, issued) in body.operations().iter().enumerate() {
        if let SolveOperation::Fill { destination, .. } = issued.operation()
            && !live.is_dead(index)
            && body.register_types()[destination.index()].scalar_count() > 1
            && !original.contains(&destination.index())
        {
            candidates[destination.index()] = Some(0_u8);
        }
    }
    for (index, issued) in body.operations().iter().enumerate() {
        if live.is_dead(index) {
            continue;
        }
        let operation = issued.operation();
        if let SolveOperation::Convert {
            operator: SolveConversionOperator::IntegerToReal,
            operand,
            ..
        } = operation
        {
            if let Some(reads) = &mut candidates[operand.index()] {
                *reads = reads.saturating_add(1);
            }
        } else {
            visit_demanded_reads(operation, live.unused_captures(index), |register| {
                candidates[register.index()] = None;
            });
        }
    }
    let mut extended = candidates
        .into_iter()
        .enumerate()
        .filter_map(|(register, reads)| (reads == Some(1)).then_some(register))
        .collect::<Vec<_>>();
    if extended.is_empty() {
        return None;
    }
    extended.extend_from_slice(original);
    Some(extended)
}
