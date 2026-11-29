//! Elide a private chain of tensor copies by recording its writes in order.
use serde::Serialize;

use super::super::span::Span;
use super::{SolveOperation, SolveRegisterId, TypedProgram, input};

pub(super) struct RegisterUses {
    definitions: Vec<Option<usize>>,
    reads: Vec<Vec<usize>>,
}

impl RegisterUses {
    pub(super) fn new(program: &TypedProgram) -> Self {
        let count = program.register_types().len();
        let mut definitions = vec![None; count];
        let mut reads = vec![Vec::new(); count];
        for (index, op) in program.operations().iter().enumerate() {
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
        self.reads[result.index()] == [consumer]
    }

    /// Every earlier read completed and the consuming operation lists the
    /// old value once.
    pub(super) fn consumed_at(&self, result: SolveRegisterId, consumer: usize) -> bool {
        self.reads[result.index()]
            .split_last()
            .is_some_and(|(&last, earlier)| last == consumer && earlier.last() != Some(&consumer))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct Write {
    producer: usize,
    result: usize,
    offset: u32,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct Read {
    operation: usize,
    destination: usize,
    value: usize,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct SparseUpdates {
    writes: Vec<Write>,
    reads: Vec<Read>,
    capacity: u32,
    span: Option<Span>,
}

impl SparseUpdates {
    pub(super) fn capacity(&self) -> u32 {
        self.capacity
    }

    pub(super) fn collect(
        program: &TypedProgram,
        uses: &RegisterUses,
        mut result: SolveRegisterId,
        mut consumer: usize,
        inputs: &[usize],
        allow_span: bool,
    ) -> Option<Self> {
        let extent = program.register_types()[result.index()].scalar_count();
        let mut capacity = 0u32;
        let mut writes = Vec::new();
        let mut reads = Vec::new();
        loop {
            let producer = uses.producer(result, consumer)?;
            let update = program.operations()[producer].operation();
            let (aggregate, cells) = written_cells(program, update, extent)?;
            capacity = capacity.checked_add(cells)?;
            if capacity > (extent / 4).max(1) {
                return None;
            }
            record_reads(
                program,
                &uses.reads[result.index()],
                consumer,
                update,
                &mut reads,
            )?;
            writes.push(Write {
                producer,
                result: result.index(),
                offset: capacity,
            });
            if input(program, aggregate).is_some_and(|arg| inputs.contains(&arg)) {
                break;
            }
            result = aggregate;
            consumer = producer;
        }
        writes.reverse();
        for write in &mut writes {
            write.offset = capacity - write.offset;
        }
        let span = if allow_span && writes.len() == 1 && capacity > 1 {
            Span::of(
                program.register_types(),
                program.operations()[writes[0].producer].operation(),
            )
        } else {
            None
        };
        Some(Self {
            writes,
            reads,
            capacity,
            span,
        })
    }
}

fn written_cells(
    program: &TypedProgram,
    update: &SolveOperation,
    extent: u32,
) -> Option<(SolveRegisterId, u32)> {
    match update {
        SolveOperation::UpdateElement { aggregate, .. } => Some((*aggregate, 1)),
        SolveOperation::UpdateSlice {
            aggregate, value, ..
        }
        | SolveOperation::UpdateView {
            aggregate, value, ..
        } => {
            let count = program.register_types()[value.index()].scalar_count();
            (count > 0 && count <= extent / 4).then_some((*aggregate, count))
        }
        _ => None,
    }
}

fn record_reads(
    program: &TypedProgram,
    uses: &[usize],
    consumer: usize,
    update: &SolveOperation,
    reads: &mut Vec<Read>,
) -> Option<()> {
    let mut chain_edge = false;
    for &operation in uses {
        if operation == consumer && !chain_edge {
            chain_edge = true;
        } else {
            let (destination, value) =
                forwarded_element(update, program.operations()[operation].operation())?;
            reads.push(Read {
                operation,
                destination: destination.index(),
                value: value.index(),
            });
        }
    }
    chain_edge.then_some(())
}

fn forwarded_element(
    update: &SolveOperation,
    read: &SolveOperation,
) -> Option<(SolveRegisterId, SolveRegisterId)> {
    let SolveOperation::UpdateElement {
        destination,
        value,
        indices,
        ..
    } = update
    else {
        return None;
    };
    let SolveOperation::ProjectElementDynamic {
        destination: projected,
        aggregate,
        indices: coordinates,
    } = read
    else {
        return None;
    };
    // The write still checks its bounds in program order. Its exact
    // coordinates and the value register are immutable.
    (destination == aggregate && indices == coordinates).then_some((*projected, *value))
}
