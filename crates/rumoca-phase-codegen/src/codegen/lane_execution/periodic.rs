use minijinja::Value;
use rumoca_ir_solve as solve;
use rumoca_phase_solve::periodic_updates::prepare_parameter_clock;

use super::{refuse, scalar_block_value};
use crate::errors::CodegenError;

const FEATURE: &str = "clocks";

pub(super) fn value(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    if problem.clocks.periodic_event_schedules.is_empty() {
        return Ok(Value::from(()));
    }
    let clock = prepare_parameter_clock(problem, true).map_err(|reason| refuse(FEATURE, reason))?;
    let history_copies = clock.disjoint_history_copies();
    let mut rollback_count = 0;
    let assignments = clock
        .assignments
        .into_iter()
        .map(|update| {
            let assignment = update.program;
            let rows = scalar_block_value(
                vec![assignment.program().to_vec()],
                vec![assignment.span()],
                (0..update.output_count).collect(),
                pure_calls,
                FEATURE,
            )?;
            let rollback_start = rollback_count;
            rollback_count += update.output_count;
            Ok(minijinja::context! {
                rows => rows, targets => update.targets, output_count => update.output_count,
                rollback_start => rollback_start,
            })
        })
        .collect::<Result<Vec<_>, CodegenError>>()?;
    Ok(minijinja::context! {
        activation => clock.activation,
        schedule => super::super::solve_lazy::clock_render_schedule(clock.schedule),
        assignments => assignments,
        rollback_count => rollback_count,
        history_copies => Value::from_serialize(history_copies),
        pre_bindings => Value::from_serialize(clock.pre_bindings),
    })
}
