//! A direct initialization writer consumes one fixed matrix and publishes
//! its Boolean into one otherwise unwritten discrete value. Later writes
//! may append only to a v4 output already established by this sequence.

use super::*;
use std::collections::{BTreeMap, BTreeSet};

impl SolveEventAction {
    pub fn matrix_receiver(&self) -> Option<usize> {
        let SolveEventActionKind::Matrix(output) = &self.kind else {
            return None;
        };
        output.receiver
    }
}

#[derive(Default)]
pub(super) struct Writes<'a> {
    labels: BTreeMap<&'a str, Option<SolveMatrixWrite>>,
    receivers: BTreeSet<usize>,
    written: Option<EventWrites>,
}

impl<'a> Writes<'a> {
    pub(super) fn check(
        &mut self,
        problem: &SolveProblem,
        row: usize,
        output: &'a SolveMatrixOutput,
    ) -> Result<(), &'static str> {
        let write = output.receiver.map(|_| output.write);
        if write == Some(SolveMatrixWrite::Append4) {
            if self.labels.get(output.label()) != Some(&Some(SolveMatrixWrite::Replace4)) {
                return Err("a MAT append needs a preceding initialization v4 replacement");
            }
        } else if self.labels.insert(output.label(), write).is_some() {
            return Err("each matrix output requires one independent event owner");
        }
        let Some(variable) = output.receiver else {
            return Ok(());
        };
        let layout = &problem.solve_layout;
        let action = &problem.events.actions[row];
        let condition = problem
            .events
            .action_conditions
            .programs()
            .get(row)
            .ok_or("a matrix receipt requires an individual condition")?;
        if action.clock_owner.is_some()
            || !action.message.parts.is_empty()
            || !matches!(condition.as_slice(),
                [LinearOp::LoadP { dst, index }, LinearOp::StoreOutput { src }]
                if src == dst && Some(*index) == layout.initial_event_parameter_index)
        {
            return Err("a matrix receipt requires a direct initial() activation");
        }
        let Some(SolveVariableStorageRun {
            role: SolveVariableStorageRole::DiscreteValue,
            value_kind: SolveVariableValueKind::Boolean,
            base: ScalarSlot::P { index, .. },
            scalar_count: 1,
        }) = layout.variable_storage_runs.get(variable)
        else {
            return Err("a matrix receipt requires one scalar discrete Boolean");
        };
        let writes = self.written.get_or_insert_with(|| event_writes(problem));
        if writes.opaque || writes.parameters.contains(index) || !self.receivers.insert(*index) {
            return Err("a matrix receipt requires one exclusive writer");
        }
        check_source(problem, writes, output, *index)
    }
}

fn check_source(
    problem: &SolveProblem,
    writes: &EventWrites,
    output: &SolveMatrixOutput,
    target: usize,
) -> Result<(), &'static str> {
    let [
        load,
        LinearOp::Const { dst, value },
        LinearOp::PureCall {
            input_starts, site, ..
        },
        _,
    ] = output.program.programs()[0].as_slice()
    else {
        return Err("an initialization matrix requires a direct parameter");
    };
    let Some(run) = load.storage_run() else {
        return Err("initialization matrix input must be a fixed storage read");
    };
    let width = output.program.stored_output_count();
    let append = output.write == SolveMatrixWrite::Append4;
    if run.input != TensorInputKind::P
        || run.count != width
        || !matches!(input_starts.as_ref(), [matrix, flag] if Some(*matrix) == run.registers && flag == dst)
        || !matches!(site.inputs(), [matrix, flag] if matrix == site.outputs()[0].value_type()
            && flag.dimensions().is_empty() && matches!(flag.element_type(), SolveScalarType::Boolean))
        || *value != f64::from(append)
    {
        return Err("matrix operands disagree with the initialization writer");
    }
    let end = run
        .first
        .checked_add(width)
        .ok_or("matrix input range overflow")?;
    let layout = &problem.solve_layout;
    let whole_parameter = layout.variable_storage_runs.iter().any(|storage| {
        storage.role == SolveVariableStorageRole::Parameter
            && storage.value_kind == SolveVariableValueKind::Real
            && storage.scalar_count == width
            && matches!(storage.base, ScalarSlot::P { index, .. } if index == run.first)
    });
    let source = run.first..end;
    let initialization = &problem.initialization;
    let coupled = initialization
        .update_targets()
        .iter()
        .chain(initialization.projection_unknowns())
        .any(|slot| {
            matches!(slot, ScalarSlot::P { index, .. }
            if *index == target || source.contains(index))
        });
    if !whole_parameter
        || end > layout.parameter_count
        || writes.parameters.range(source).next().is_some()
        || coupled
    {
        return Err("matrix inputs and output must be independent of initialization equations");
    }
    Ok(())
}
