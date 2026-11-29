use super::super::{SolveRegisterId, SolveSpannedOperation, TypedProgram};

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

    pub(super) fn producer(&self, result: SolveRegisterId, before: usize) -> Option<usize> {
        self.definitions[result.index()].filter(|index| *index < before)
    }

    pub(super) fn only_used_at(&self, result: SolveRegisterId, consumer: usize) -> bool {
        self.readers(result) == [consumer]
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
