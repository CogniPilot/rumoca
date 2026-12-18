//! Template values for one tick of a construction-ordered clock partition.
use super::*;
use crate::codegen::render_solve::SolveRowValue;
use rumoca_phase_solve::periodic_updates::{PeriodicUpdateBody, prepare_parameter_update};

fn row(program: &[solve::LinearOp]) -> Value {
    Value::from_object(SolveRowValue::new(Arc::new(vec![program.to_vec()]), 0))
}

fn assignment(update: &solve::GuardedAssignmentProgram) -> Option<Value> {
    let update = prepare_parameter_update(update)?;
    let body = match update.body {
        PeriodicUpdateBody::Unconditional(program) => minijinja::context! {
            kind => "unconditional", program => row(program)
        },
        PeriodicUpdateBody::Conditional(program) => {
            let arms: Vec<_> = program
                .arms
                .iter()
                .map(|arm| {
                    minijinja::context! {
                        condition => row(&arm.condition), result => row(&arm.result)
                    }
                })
                .collect();
            minijinja::context! { kind => "conditional", arms => arms, fallback => row(&program.fallback) }
        }
    };
    Some(minijinja::context! {
        body => body, targets => update.targets, output_count => update.output_count,
    })
}

/// Per clock partition step: its parameter assignment, or `none` when
/// the step is not one the WGSL periodic tick prints (the template refuses it).
pub(super) fn assignments(problem: &solve::SolveProblem) -> Value {
    problem
        .discrete
        .clock_partition_order
        .iter()
        .map(|step| {
            let solve::ClockPartitionStep::GuardedAssignment { program_index } = step else {
                return Value::from(());
            };
            assignment(&problem.discrete.guarded_assignments[*program_index])
                .unwrap_or_else(|| Value::from(()))
        })
        .collect()
}

pub(super) fn pulse_memories(problem: &solve::SolveProblem) -> Value {
    let discrete = &problem.discrete;
    discrete
        .rhs
        .programs()
        .iter()
        .zip(&discrete.update_targets)
        .map(|(program, target)| {
            minijinja::context! { program => row(program), target => target }
        })
        .collect()
}
