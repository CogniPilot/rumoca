//! A direct transaction entry supplies its own root instead of a scalar row.

use super::{Binding, Carrier, CompileError, Frame, error, owner_bound, solve};
use rumoca_eval_solve::EventTransactionOutcome;

pub(crate) struct Transaction {
    table: solve::SolvePureCallTable,
    program: solve::EventTransactionProgram,
    capacity: usize,
}

impl Transaction {
    pub(in crate::emit) fn bind(
        table: &solve::SolvePureCallTable,
        program: &solve::EventTransactionProgram,
    ) -> Result<Self, CompileError> {
        if !table.matches_site(program.site()) {
            return Err(error("transaction owner mismatch"));
        }
        let capacity = if program.assertion_count() == 0 {
            0
        } else {
            owner_bound(table, program.site().owner(), &mut Vec::new())?
        };
        Ok(Self {
            table: table.clone(),
            program: program.clone(),
            capacity,
        })
    }

    pub(super) fn table(&self) -> &solve::SolvePureCallTable {
        &self.table
    }

    pub(crate) fn site(&self) -> &solve::SolvePureCallSite {
        self.program.site()
    }

    pub(in crate::emit) fn observes(&self) -> bool {
        self.capacity != 0
    }

    pub(in crate::emit) fn execute(
        &self,
        input: &[u64],
        output: &mut [u64],
        call: impl FnOnce(&mut [u64]) -> Result<u8, CompileError>,
    ) -> Result<EventTransactionOutcome, CompileError> {
        let mut carrier = Carrier {
            source: Binding::Transaction(self),
            capacity: self.capacity,
            roots: Default::default(),
            frames: Vec::new(),
            records: Vec::new(),
        };
        let root = Frame {
            owner: self.site().owner(),
            _arguments: input.to_vec(),
            operation: std::ptr::from_ref(&self.program) as usize,
            loops: Vec::new(),
            regions: Vec::new(),
            first_record: 0,
        };
        let status = carrier.execute_scoped(Some(root), || call(output))?;
        let stopped = i64::from(status) == crate::emit::status::ASSERTION_STOP;
        if !stopped {
            crate::emit::status::check(status)?;
        }
        self.project(carrier.records, stopped, output)
    }

    fn project(
        &self,
        records: Vec<super::Record>,
        stopped: bool,
        output: &mut [u64],
    ) -> Result<EventTransactionOutcome, CompileError> {
        let outputs = self.site().outputs();
        let mut failed_predicates = Vec::new();
        let mut fatal = false;
        for record in records {
            if fatal {
                return Err(error("observation after a fatal transaction check"));
            }
            let level = outputs
                .get(record.predicate)
                .and_then(solve::SolvePureCallOutput::assertion_level)
                .ok_or_else(|| error("transaction predicate is foreign"))?;
            fatal = level == solve::SolveAssertionLevel::Error;
            if stopped {
                failed_predicates.push(record.predicate);
                continue;
            }
            // The helper publishes the predicate eagerly. Its final ordinary
            // stores may have replaced a fold's failed-only message cells.
            for (index, bits) in record.captures {
                let offset = outputs[..index]
                    .iter()
                    .map(|item| item.value_type().scalar_count() as usize)
                    .sum::<usize>();
                output[offset..offset + bits.len()].copy_from_slice(&bits);
            }
        }
        if stopped != fatal {
            return Err(error("transaction stop disagrees with its observations"));
        }
        Ok(if stopped {
            EventTransactionOutcome::Stopped { failed_predicates }
        } else {
            EventTransactionOutcome::Returned(())
        })
    }
}
