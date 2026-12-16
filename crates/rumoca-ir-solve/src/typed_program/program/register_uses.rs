use super::{SolveOperation, SolveRegisterId, SolveSpannedOperation, TypedProgram};

pub(super) struct RegisterUses {
    definitions: Vec<Option<usize>>,
    reads: Vec<Vec<usize>>,
}

impl RegisterUses {
    pub(super) fn for_program(program: &TypedProgram) -> Self {
        Self::new(program.register_types().len(), program.operations())
    }

    pub(super) fn new(count: usize, operations: &[SolveSpannedOperation]) -> Self {
        let mut definitions = vec![None; count];
        let mut reads = vec![Vec::new(); count];
        for (index, op) in operations.iter().enumerate() {
            op.operation()
                .visit_output_registers(|r| definitions[r.index()] = Some(index));
            op.operation()
                .visit_input_registers(|r| reads[r.index()].push(index));
        }
        Self { definitions, reads }
    }

    /// The uses a C printer reads: those of [`Self::new`], except the indices
    /// of an element access placed at a static offset (`static_offsets`, per
    /// operation), which the C never prints.
    pub(super) fn printed(
        count: usize,
        operations: &[SolveSpannedOperation],
        static_offsets: &[Option<u32>],
    ) -> Self {
        let mut definitions = vec![None; count];
        let mut reads = vec![Vec::new(); count];
        for (index, op) in operations.iter().enumerate() {
            op.operation()
                .visit_output_registers(|r| definitions[r.index()] = Some(index));
            let placed = static_offsets.get(index).is_some_and(Option::is_some);
            visit_printed_inputs(op.operation(), placed, |r| reads[r.index()].push(index));
        }
        Self { definitions, reads }
    }

    pub(super) fn producer(&self, result: SolveRegisterId, before: usize) -> Option<usize> {
        self.definitions[result.index()].filter(|index| *index < before)
    }

    pub(super) fn only_used_at(&self, result: SolveRegisterId, consumer: usize) -> bool {
        self.readers(result) == [consumer]
    }

    /// Per register, by index: the operations that read it, once per read.
    pub(super) fn all_readers(&self) -> &[Vec<usize>] {
        &self.reads
    }

    pub(super) fn readers(&self, result: SolveRegisterId) -> &[usize] {
        &self.reads[result.index()]
    }

    /// Every earlier read completed and the consuming operation lists the
    /// old value once.
    pub(super) fn consumed_at(&self, result: SolveRegisterId, consumer: usize) -> bool {
        self.readers(result)
            .split_last()
            .is_some_and(|(&last, earlier)| last == consumer && earlier.last() != Some(&consumer))
    }
}

/// The registers the C reads for `operation`: all its inputs, except the
/// indices of an element access `placed` at a static offset.
fn visit_printed_inputs(
    operation: &SolveOperation,
    placed: bool,
    mut visit: impl FnMut(SolveRegisterId),
) {
    match operation {
        SolveOperation::ProjectElementDynamic { aggregate, .. } if placed => visit(*aggregate),
        SolveOperation::UpdateElement {
            aggregate, value, ..
        } if placed => {
            visit(*aggregate);
            visit(*value);
        }
        _ => operation.visit_input_registers(visit),
    }
}
