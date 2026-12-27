//! The retained FMI host supplies the state prefix for each trial. Exact
//! assignments settle the remaining Y slots before the original derivative
//! tensor runs. No stage may write an integrator-owned coordinate.

use super::*;
use crate::{RetainedAssertionRoot, StagedRefreshStep};

impl NativeRefreshAssignmentSchedule {
    pub(crate) fn for_fmi_states(
        root: &RetainedAssertionRoot,
    ) -> Result<Self, NativeScheduleRefusal> {
        let model = root.model();
        let problem = &model.problem;
        derived_discrete::refuse_event_owners(problem, None)?;
        if !problem.discrete.rhs.is_empty() {
            return Err(NativeRefreshAssignmentRefusal(
                "native FMI continuous evaluation cannot execute discrete updates",
            )
            .into());
        }
        let operation = root
            .try_derivative_operation()
            .map_err(|_| {
                NativeRefreshAssignmentRefusal(
                    "FMI derivative extent differs from the state vector",
                )
            })?
            .try_causal_operation()
            .map_err(|_| {
                NativeRefreshAssignmentRefusal("FMI derivatives require an exact causal refresh")
            })?;
        let source = operation.source();
        let states = source.vector_extent();
        let external = problem.layout.y_scalars();
        let work_layout =
            problem
                .layout
                .with_private_y(states)
                .ok_or(NativeRefreshAssignmentRefusal(
                    "native derivative workspace overflows",
                ))?;
        let mut stages = algebraic_stages(model)?;
        stages.push(NativeRefreshAssignmentStage {
            integer_bindings: Default::default(),
            source: NativeStageSource::Derivatives,
            targets: coverage::Coverage::dense(external..work_layout.y_scalars()),
            value_kernel: source.values().clone(),
        });
        let state_inputs = coverage::Coverage::dense(0..states);
        let targets = stages.iter().map(|stage| &stage.targets);
        if states == 0
            || states > external
            || !coverage::complete(
                std::iter::once(&state_inputs).chain(targets),
                work_layout.y_scalars(),
            )?
        {
            return Err(NativeRefreshAssignmentRefusal(
                "FMI assignments must cover every non-state slot exactly once",
            )
            .into());
        }
        let mut inputs = typed_inputs::TypedInputs::classify(problem)?;
        typed_inputs::bind_stages(&mut stages, &mut inputs, &[])?;
        let lane_bytes =
            states
                .checked_mul(size_of::<f64>())
                .ok_or(NativeRefreshAssignmentRefusal(
                    "native derivative lane extent overflows",
                ))?;
        Ok(Self {
            stages,
            derivative_count: states,
            derived_outputs: Vec::new(),
            input_lane_bytes: inputs.lane_bytes,
            inputs,
            work_layout,
            lane_bytes,
            call_table_lineage: Some(source.calls().native_source_lineage().clone()),
            carried: NativeCarriedState::default(),
        })
    }
}

/// Use the complete algebraic plan, including outputs that the right-hand
/// side does not read. Materialize only programs of the issued sequence.
fn algebraic_stages(model: &crate::SolveModel) -> Checked<Vec<NativeRefreshAssignmentStage>> {
    let continuous = &model.problem.continuous;
    let owners = &continuous.refresh_owners;
    let plan = owners.algebraic();
    let schedule = plan.stage_schedule(&model.artifacts.continuous.structural);
    let steps = owners.staged_refresh_steps(plan, schedule).map_err(|_| {
        NativeRefreshAssignmentRefusal("FMI algebraic refresh has no complete assignment schedule")
    })?;
    let mut stages = Vec::new();
    for step in steps {
        let StagedRefreshStep::Assignments(assignments) = step else {
            return refused("native FMI algebraic refresh requires projection");
        };
        for &id in assignments.program_ids() {
            let program =
                owners
                    .exact_assignment_program(id)
                    .ok_or(NativeRefreshAssignmentRefusal(
                        "FMI assignment has no issued program",
                    ))?;
            stages.push(algebraic_stage(program, &continuous.implicit_rhs)?);
        }
    }
    Ok(stages)
}

fn algebraic_stage(
    program: &crate::ExactRefreshAssignmentProgram,
    source: &ComputeBlock,
) -> Checked<NativeRefreshAssignmentStage> {
    let targets = program.target_indices();
    let Some(&start) = targets.first() else {
        return refused("FMI assignment program has no targets");
    };
    let end = start
        .checked_add(targets.len())
        .ok_or(NativeRefreshAssignmentRefusal(
            "FMI assignment span overflows",
        ))?;
    if targets.iter().copied().ne(start..end) {
        return refused("native FMI tuple assignment needs consecutive targets");
    }
    let block = program.final_scalar_program(source).map_err(|_| {
        NativeRefreshAssignmentRefusal("FMI assignment does not match its checked source")
    })?;
    Ok(NativeRefreshAssignmentStage {
        integer_bindings: Default::default(),
        source: NativeStageSource::Continuous {
            node: program.source().node() as usize,
        },
        targets: coverage::Coverage::dense(start..end),
        value_kernel: ComputeBlock::from_scalar_program_block(block),
    })
}
