//! Tangent evaluators the runtime prepares once per projection plan.

use super::*;

/// The tangent evaluator of each projection block's tearing over the
/// solver-Y JVP rows `jvp`, aligned with `plan.blocks`.
pub(super) fn torn_tangent_evaluators(
    plan: &solve::AlgebraicProjectionPlan,
    jvp: &solve::ScalarProgramBlock,
    compiled: bool,
) -> Rc<[Option<rumoca_eval_solve::TornTangentEvaluator>]> {
    // One-direction plans all read the same JVP rows; prepare them once.
    let mut shared = None;
    plan.blocks
        .scalar_blocks()
        .iter()
        .map(|block| {
            let tearing = block.tearing.as_ref()?;
            // A backend-compiled JVP answers each direction natively, faster
            // than the interpreted lane widening and with the same values.
            let plan = if compiled {
                solve::TornTangentPlan::derive_directional(tearing, jvp)
            } else {
                solve::TornTangentPlan::derive(tearing, jvp)
            }
            .ok()?;
            rumoca_eval_solve::TornTangentEvaluator::sharing_directions(plan, jvp, &mut shared).ok()
        })
        .collect()
}

/// The colored tangent evaluator of each projection block's issued Jacobian
/// application, aligned with `plan.blocks` and their structures.
pub(super) fn colored_tangent_evaluators(
    plan: &solve::AlgebraicProjectionPlan,
    structures: &solve::ContinuousStructuralArtifacts,
) -> Rc<[Option<rumoca_eval_solve::ColoredTangentEvaluator>]> {
    // Blocks over one shared source program share its widening and preparation.
    let mut widened = solve::TangentLaneCatalog::default();
    let mut prepared = rumoca_eval_solve::PreparedLaneCatalog::default();
    plan.blocks
        .scalar_blocks()
        .iter()
        .zip(structures.algebraic_projection())
        .map(|(block, structure)| {
            if !rumoca_eval_solve::projection_policy::jacobian_sources().colored_lanes {
                return None;
            }
            let application = structure.jacobian_application().filter(|application| {
                application.rows() == block.rows && application.y_indices() == block.y_indices
            })?;
            let plan = solve::ColoredTangentPlan::derive_sharing(application, &mut widened).ok()?;
            Some(rumoca_eval_solve::ColoredTangentEvaluator::sharing(
                plan,
                &mut prepared,
            ))
        })
        .collect()
}

/// One torn block's tangent issued as assignment rows over its extended slots
/// and compiled as its issued programs: the coefficients, where they are one of
/// their own, and one tear column that runs once per tear.
pub(super) struct CompiledTornTangent {
    issued: solve::TornTangentSchedule,
    coefficients: Option<Rc<dyn CompiledSolveAssignmentSchedule>>,
    column: Rc<dyn CompiledSolveAssignmentSchedule>,
    /// The issued slots; the seed slots are zero between evaluations.
    slots: RefCell<Vec<f64>>,
}

/// Each torn block's compiled tangent schedules, aligned with `evaluators`,
/// commits included. A plan the issuer refuses or a schedule the backend
/// declines keeps the per-row tangent and its committing sweeps.
pub(super) fn compiled_torn_tangents(
    evaluators: &[Option<rumoca_eval_solve::TornTangentEvaluator>],
    jvp: &solve::ScalarProgramBlock,
    backend: Option<&Rc<dyn SolveExecutionBackend>>,
    y_len: usize,
) -> Rc<[Option<Rc<CompiledTornTangent>>]> {
    evaluators
        .iter()
        .map(|evaluator| {
            let backend = backend?;
            let issued = optional_compiled(
                "torn_tangent_schedule",
                evaluator.as_ref()?.plan().issue_schedule(jvp, y_len),
            )?;
            let compile = |rows| {
                optional_compiled(
                    "torn_tangent_rows",
                    backend.compile_issued_assignment_rows(rows),
                )
            };
            let coefficients = match issued.coefficients() {
                Some(rows) => Some(compile(rows)?),
                None => None,
            };
            let column = compile(issued.column())?;
            Some(Rc::new(CompiledTornTangent {
                issued,
                coefficients,
                column,
                slots: RefCell::new(Vec::new()),
            }))
        })
        .collect()
}

impl CompiledTornTangent {
    /// The reduced tear Jacobian at `y`, with the per-row tangent's outcomes
    /// ([`rumoca_eval_solve::eval_torn_tangent_schedule`]).
    pub(super) fn eval(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        tables: &[rumoca_core::ExternalTableData],
    ) -> Result<Option<rumoca_eval_solve::TornTangentJacobian>, RuntimeSolveError> {
        let layout = self.issued.slots();
        if y.len() != layout.y {
            return Err(RuntimeSolveError::solve_ir(
                "torn tangent point differs from its issued solver Y",
            ));
        }
        let mut slots = self.slots.borrow_mut();
        resize_runtime_values(&mut slots, layout.total, 0.0, "torn tangent slots")?;
        match self.issued.point_reads() {
            Some(reads) => {
                for read in reads {
                    slots[read.clone()].copy_from_slice(&y[read.clone()]);
                }
            }
            None => slots[..layout.y].copy_from_slice(y),
        }
        rumoca_eval_solve::eval_torn_tangent_schedule(
            &self.issued,
            &mut slots,
            &mut |program, slots| match (program, &self.coefficients) {
                (rumoca_eval_solve::TornTangentProgram::Coefficients, Some(schedule)) => {
                    schedule.call(slots, p, t, tables)
                }
                (rumoca_eval_solve::TornTangentProgram::Coefficients, None) => Ok(()),
                (rumoca_eval_solve::TornTangentProgram::Column, _) => {
                    self.column.call(slots, p, t, tables)
                }
            },
        )
    }
}
