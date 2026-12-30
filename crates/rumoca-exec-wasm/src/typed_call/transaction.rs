//! Bind the event owner and its observation layout at compilation.

#[cfg(feature = "precompiled-programs")]
mod precompiled;
#[cfg(feature = "precompiled-programs")]
pub use precompiled::PrecompiledEventTransaction;

use super::checked_assertions::decode::{invalid_carrier, visit_records};
use super::link::AssertionMode;
use super::observations::{ObservationPlan, ObservationSource};
use super::{CompiledTypedCallWasm, PreparedTypedCallWasm, TypedCallFault, TypedCallFaultKind};
use crate::WasmCompileError;
use rumoca_eval_solve::EventTransactionOutcome;
use rumoca_ir_solve as solve;

/// A solver transaction can stop before the target tuple is initialized.
pub struct PreparedEventTransactionWasm {
    call: PreparedTypedCallWasm,
    carrier: Option<ObservationPlan>,
}

fn assertion_mode(program: &solve::EventTransactionProgram) -> AssertionMode {
    let owner = program.site().owner();
    if program.assertion_count() == 0 {
        AssertionMode::Transaction(owner)
    } else {
        AssertionMode::ObservedTransaction(owner)
    }
}

impl PreparedEventTransactionWasm {
    pub fn compile(
        table: &solve::SolvePureCallTable,
        program: &solve::EventTransactionProgram,
    ) -> Result<Self, WasmCompileError> {
        let (call, carrier) =
            PreparedTypedCallWasm::prepare(table, program.site(), assertion_mode(program))?;
        Ok(Self { call, carrier })
    }

    pub fn artifact(&self) -> &CompiledTypedCallWasm {
        self.call.artifact()
    }

    pub fn call(
        &self,
        input: &[u64],
        output: &mut [u64],
        scratch: &mut [u64],
    ) -> Result<EventTransactionOutcome, WasmCompileError> {
        let stop = match self.call.call(input, output, scratch) {
            Ok(()) => None,
            Err(WasmCompileError::TypedSource(fault))
                if fault.kind == TypedCallFaultKind::AssertionFailed =>
            {
                Some(fault)
            }
            Err(error) => return Err(error),
        };
        let Some(carrier) = &self.carrier else {
            return match stop {
                None => Ok(EventTransactionOutcome::Returned(())),
                Some(_) => Err(invalid_carrier()),
            };
        };
        let mut failed_predicates = Vec::new();
        let mut stopped = false;
        visit_records(carrier, scratch, |source, payload| {
            if stopped {
                return Err(invalid_carrier());
            }
            let index = source.predicate_output();
            let level = self
                .artifact()
                .layout()
                .outputs
                .get(index)
                .and_then(solve::SolvePureCallOutput::assertion_level)
                .ok_or_else(invalid_carrier)?;
            if level == solve::SolveAssertionLevel::Error {
                check_stop(source, stop.as_ref().ok_or_else(invalid_carrier)?)?;
                stopped = true;
            }
            if stop.is_some() {
                failed_predicates.push(index);
            } else {
                self.write_warning(source, payload, output)?;
            }
            Ok(())
        })?;
        if stopped {
            Ok(EventTransactionOutcome::Stopped { failed_predicates })
        } else if stop.is_some() {
            Err(invalid_carrier())
        } else {
            Ok(EventTransactionOutcome::Returned(()))
        }
    }

    // A completed fold returns inactive predicate cells. Its failed warning
    // and captures are the suffix of the corresponding executed record.
    fn write_warning(
        &self,
        source: &ObservationSource,
        mut payload: &[u64],
        output: &mut [u64],
    ) -> Result<(), WasmCompileError> {
        let outputs = &self.artifact().layout().outputs;
        let offset = |index| {
            outputs[..index]
                .iter()
                .map(|item| item.value_type().scalar_count() as usize)
                .sum::<usize>()
        };
        output[offset(source.predicate_output())] = 0;
        for &index in source.projected_captures.iter().rev() {
            let count = outputs[index].value_type().scalar_count() as usize;
            let start = payload
                .len()
                .checked_sub(count)
                .ok_or_else(invalid_carrier)?;
            let cell = offset(index);
            output[cell..cell + count].copy_from_slice(&payload[start..]);
            payload = &payload[..start];
        }
        Ok(())
    }
}

fn check_stop(source: &ObservationSource, fault: &TypedCallFault) -> Result<(), WasmCompileError> {
    let origin = source.frames().last().ok_or_else(invalid_carrier)?;
    if origin.owner() != fault.owner
        || Some(origin.operation()) != fault.operation
        || origin.region_path() != fault.region_path
        || source.source_span() != fault.provenance
    {
        return Err(invalid_carrier());
    }
    Ok(())
}
