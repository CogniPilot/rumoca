//! Final evaluator adapter for one checked tensor-native event transaction.

use rumoca_ir_solve as solve;

use crate::{EvalSolveError, TypedValue, checked_scalar_payload_value, typed_kind_from_scalar};

/// A stopped transaction publishes only the failed predicate output indices.
/// Its target and message cells are not a returned tuple.
#[must_use]
#[derive(Debug, PartialEq)]
pub enum EventTransactionOutcome<T = ()> {
    Returned(T),
    Stopped { failed_predicates: Vec<usize> },
}

/// Prepared evaluator boundary for one [`solve::EventTransactionProgram`].
///
/// Aggregate inputs and outputs remain typed ranges in Solve IR. This adapter
/// materializes their scalar payload only while invoking the checked owner.
#[derive(Clone)]
pub struct PreparedEventTransactionProgram {
    program: solve::EventTransactionProgram,
    input_scalar_count: usize,
    output_scalar_count: usize,
    target_scalar_count: usize,
    scalar_targets: Box<[solve::ScalarSlot]>,
    assertion_scalar_offsets: Box<[usize]>,
}

impl PreparedEventTransactionProgram {
    pub fn new(
        program: &solve::EventTransactionProgram,
        table: &solve::SolvePureCallTable,
    ) -> Result<Self, EvalSolveError> {
        if !table.matches_site(program.site()) {
            return Err(shape_error(
                program,
                "event transaction does not match its issued pure-call owner",
            ));
        }
        let input_scalar_count = checked_scalar_count(
            program.inputs().iter().map(|input| input.value_type()),
            program,
        )?;
        let output_scalar_count = program.site().output_scalar_count().ok_or_else(|| {
            shape_error(program, "event transaction output scalar count overflows")
        })?;
        let target_scalar_count = checked_scalar_count(
            program.targets().iter().map(|target| target.value_type()),
            program,
        )?;
        let mut scalar_targets = Vec::with_capacity(target_scalar_count);
        for target in program.targets() {
            for offset in 0..target.value_type().scalar_count() as usize {
                scalar_targets.push(offset_slot(target.base(), offset, program)?);
            }
        }
        let mut assertion_scalar_offsets = Vec::with_capacity(program.assertion_count());
        let mut offset = 0usize;
        for output in program.site().outputs() {
            if output.kind() == solve::SolvePureCallOutputKind::AssertionPredicate {
                assertion_scalar_offsets.push(offset);
            }
            offset = offset
                .checked_add(output.value_type().scalar_count() as usize)
                .ok_or_else(|| {
                    shape_error(program, "event transaction assertion offset overflows")
                })?;
        }
        Ok(Self {
            program: program.clone(),
            input_scalar_count,
            output_scalar_count,
            target_scalar_count,
            scalar_targets: scalar_targets.into_boxed_slice(),
            assertion_scalar_offsets: assertion_scalar_offsets.into_boxed_slice(),
        })
    }

    #[must_use]
    pub const fn program(&self) -> &solve::EventTransactionProgram {
        &self.program
    }

    #[must_use]
    pub const fn input_scalar_count(&self) -> usize {
        self.input_scalar_count
    }

    #[must_use]
    pub const fn output_scalar_count(&self) -> usize {
        self.output_scalar_count
    }

    #[must_use]
    pub const fn target_scalar_count(&self) -> usize {
        self.target_scalar_count
    }

    /// Final evaluator storage adapter for the checked compact target ranges.
    #[must_use]
    pub const fn scalar_targets(&self) -> &[solve::ScalarSlot] {
        &self.scalar_targets
    }

    /// Predicate positions in the complete typed assertion tuple. Message
    /// captures remain observations and are never interpreted as predicates.
    #[must_use]
    pub const fn assertion_scalar_offsets(&self) -> &[usize] {
        &self.assertion_scalar_offsets
    }

    /// Stage the predicate suffix only. At least one error must prevent
    /// publication of the target cells left over from the previous call.
    pub fn project_stop(&self, failed: &[usize], output: &mut [f64]) -> Result<(), EvalSolveError> {
        let outputs = self.program.site().outputs();
        let level = |&index: &usize| outputs.get(index).and_then(|out| out.assertion_level());
        if output.len() != self.output_scalar_count
            || failed.iter().any(|index| level(index).is_none())
            || !failed
                .iter()
                .any(|index| level(index) == Some(solve::SolveAssertionLevel::Error))
        {
            return Err(shape_error(
                &self.program,
                "invalid event transaction assertion stop",
            ));
        }
        let indices = outputs
            .iter()
            .enumerate()
            .filter_map(|(index, out)| out.assertion_level().map(|_| index));
        for (&slot, index) in self.assertion_scalar_offsets.iter().zip(indices) {
            output[slot] = f64::from(!failed.contains(&index));
        }
        Ok(())
    }

    /// Evaluate the complete target/predicate tuple in one invocation scope.
    pub fn eval(
        &self,
        table: &solve::SolvePureCallTable,
        y: &[f64],
        p: &[f64],
        time: f64,
        output: &mut Vec<f64>,
    ) -> Result<EventTransactionOutcome, EvalSolveError> {
        let mut input = Vec::with_capacity(self.input_scalar_count);
        self.load_input_payload(y, p, time, &mut input)?;
        self.eval_payload(table, &input, output)
    }

    /// Materialize the checked aggregate input tuple at the evaluator/native
    /// ABI boundary without changing its IR ownership or shape.
    pub fn load_input_payload(
        &self,
        y: &[f64],
        p: &[f64],
        time: f64,
        input: &mut Vec<f64>,
    ) -> Result<(), EvalSolveError> {
        input.clear();
        input.reserve(self.input_scalar_count);
        for aggregate in self.program.inputs() {
            for offset in 0..aggregate.value_type().scalar_count() as usize {
                input.push(read_storage(
                    aggregate.source(),
                    offset,
                    y,
                    p,
                    time,
                    &self.program,
                )?);
            }
        }
        Ok(())
    }

    /// Evaluate an already materialized checked aggregate input tuple.
    pub fn eval_payload(
        &self,
        table: &solve::SolvePureCallTable,
        input: &[f64],
        output: &mut Vec<f64>,
    ) -> Result<EventTransactionOutcome, EvalSolveError> {
        if input.len() != self.input_scalar_count {
            return Err(shape_error(
                &self.program,
                "event transaction input payload has the wrong scalar width",
            ));
        }
        let mut arguments = Vec::with_capacity(self.program.inputs().len());
        let mut input_offset = 0usize;
        for aggregate in self.program.inputs() {
            let value_type = aggregate.value_type();
            let mut elements = Vec::with_capacity(value_type.scalar_count() as usize);
            let end = input_offset + value_type.scalar_count() as usize;
            for &scalar in &input[input_offset..end] {
                elements.push(typed_kind_from_scalar(scalar, value_type)?);
            }
            input_offset = end;
            arguments.push(
                TypedValue::construct(value_type.clone(), elements)
                    .map_err(|error| shape_error(&self.program, error.to_string()))?,
            );
        }
        let values = match crate::typed_program::eval_transaction(table, &self.program, &arguments)?
        {
            EventTransactionOutcome::Returned(values) => values,
            EventTransactionOutcome::Stopped { failed_predicates } => {
                return Ok(EventTransactionOutcome::Stopped { failed_predicates });
            }
        };
        output.clear();
        output.reserve(self.output_scalar_count);
        for value in values {
            for &element in value.elements() {
                output.push(
                    checked_scalar_payload_value(element)
                        .map_err(|error| error.with_source_span(Some(self.program.span())))?,
                );
            }
        }
        if output.len() != self.output_scalar_count {
            return Err(shape_error(
                &self.program,
                "event transaction owner returned the wrong scalar payload width",
            ));
        }
        Ok(EventTransactionOutcome::Returned(()))
    }
}

fn checked_scalar_count<'a>(
    types: impl IntoIterator<Item = &'a solve::SolveValueType>,
    program: &solve::EventTransactionProgram,
) -> Result<usize, EvalSolveError> {
    types.into_iter().try_fold(0usize, |count, value_type| {
        count
            .checked_add(value_type.scalar_count() as usize)
            .ok_or_else(|| shape_error(program, "event transaction scalar count overflows"))
    })
}

fn read_storage(
    source: solve::ScalarSlot,
    offset: usize,
    y: &[f64],
    p: &[f64],
    time: f64,
    program: &solve::EventTransactionProgram,
) -> Result<f64, EvalSolveError> {
    let value = match source {
        solve::ScalarSlot::Y { index, .. } => y.get(
            index
                .checked_add(offset)
                .ok_or_else(|| shape_error(program, "event transaction Y input range overflows"))?,
        ),
        solve::ScalarSlot::P { index, .. } => p.get(
            index
                .checked_add(offset)
                .ok_or_else(|| shape_error(program, "event transaction P input range overflows"))?,
        ),
        solve::ScalarSlot::Time if offset == 0 => return Ok(time),
        solve::ScalarSlot::Constant(value) if offset == 0 => return Ok(value),
        solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => None,
    };
    value.copied().ok_or_else(|| {
        shape_error(
            program,
            "event transaction input is outside runtime storage",
        )
    })
}

fn offset_slot(
    base: solve::ScalarSlot,
    offset: usize,
    program: &solve::EventTransactionProgram,
) -> Result<solve::ScalarSlot, EvalSolveError> {
    match base {
        solve::ScalarSlot::Y { index, .. } => index
            .checked_add(offset)
            .map(solve::scalar_slot_y)
            .ok_or_else(|| shape_error(program, "event transaction Y target range overflows")),
        solve::ScalarSlot::P { index, .. } => index
            .checked_add(offset)
            .map(solve::scalar_slot_p)
            .ok_or_else(|| shape_error(program, "event transaction P target range overflows")),
        solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => Err(shape_error(
            program,
            "event transaction target is not mutable storage",
        )),
    }
}

fn shape_error(
    program: &solve::EventTransactionProgram,
    message: impl Into<String>,
) -> EvalSolveError {
    EvalSolveError::ShapeContract {
        message: message.into(),
        span: Some(program.span()),
    }
}
