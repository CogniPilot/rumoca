#[cfg(test)]
mod admitted_tests;
#[cfg(test)]
mod execution_read_tests;
mod settled_view;
#[cfg(test)]
mod settled_view_tests;
#[cfg(test)]
mod untouched_tests;
use settled_view::{Coordinates, SelectedBlocks, SettledView};

use crate::RuntimeSolveError;
use crate::runtime::projection::{
    AlgebraicProjectionModel, ImplicitProjectionModel, InitialDirections, InitialHomotopySystem,
    InitialProductSink, ScaledNewtonSystem, project_initial_variables_with_homotopy,
};
use rumoca_core::Span;
use rumoca_eval_solve::JacobianEvalInputs;

use super::initial_continuation::InitialContinuationCoverage;

use super::*;

pub(super) type InitialReadCones = Box<[Box<[usize]>]>;

/// One settled point and the linearization plan for the requested rows.
/// Every column of a block Jacobian uses the same pair. The plan covers
/// the tangent read cone, which can differ from the primal execution cone.
struct InitialTangentPoint {
    coordinates: Rc<Coordinates>,
    t: f64,
    subset: Option<Rc<SelectedBlocks>>,
    /// What the zero direction gives each block of the plan at this point.
    untouched: Option<UntouchedBlocks>,
}

/// Fewest directions that share the zero direction, which is itself one more
/// to evaluate.
const MIN_SHARING_DIRECTIONS: usize = 8;

impl InitialTangentPoint {
    fn linearization(&self, settle: AlgebraicSettle) -> AlgebraicLinearization<'_> {
        AlgebraicLinearization {
            t: self.t,
            params: &self.coordinates.p,
            settle,
        }
    }
}

struct InitialProjectionModel<'a> {
    runtime: ScalarExecutionView<'a>,
    tol: f64,
    max_iters: usize,
    refreshes_algebraic_reads: bool,
    view: SettledView,
}

impl<'a> InitialProjectionModel<'a> {
    fn new(runtime: ScalarExecutionView<'a>, settle: AlgebraicSettle) -> Self {
        Self {
            runtime,
            tol: settle.tol,
            max_iters: settle.max_iters,
            refreshes_algebraic_reads: runtime.initial_rows_read_settled_view(),
            view: SettledView::default(),
        }
    }

    fn settle(&self) -> AlgebraicSettle {
        AlgebraicSettle {
            tol: self.tol,
            max_iters: self.max_iters,
        }
    }
}

impl ImplicitProjectionModel for InitialProjectionModel<'_> {
    fn eval_residual(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        admitted_output_call(
            &self.runtime.scalar.compiled_output_scratch,
            out,
            |output| {
                self.runtime.scalar.implicit_scalar_rhs.eval(
                    RowEvalPoint { y, p, t },
                    self.runtime.row_eval_context(),
                    output,
                )
            },
        )?;
        self.runtime
            .report_nonfinite_implicit_residual_inputs(t, y, out);
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        admitted_output_call(
            &self.runtime.scalar.compiled_output_scratch,
            out,
            |output| {
                self.runtime
                    .scalar
                    .implicit_projection_scalar_jacobian_v
                    .eval(
                        solve_eval::JacobianEvalInputs { y, p, t, seed: v },
                        self.runtime.row_eval_context(),
                        output,
                    )
            },
        )
    }

    fn implicit_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        self.runtime
            .model
            .problem
            .continuous
            .implicit_row_targets
            .target_at(row_idx)
    }

    #[cfg(test)]
    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self
            .runtime
            .model
            .problem
            .continuous
            .algebraic_projection_plan
    }

    fn algebraic_projection_plan_is_validated(&self) -> bool {
        false
    }

    fn algebraic_projection_block_structure(
        &self,
        block_index: usize,
    ) -> Option<&solve::ColoredJacobianStructure> {
        self.runtime
            .scalar
            .continuous_structural
            .algebraic_projection()
            .get(block_index)
    }

    fn algebraic_projection_block_invalidates_earlier(&self, block_index: usize) -> bool {
        self.runtime
            .scalar
            .continuous_structural
            .algebraic_invalidates_earlier(block_index)
            .unwrap_or(true)
    }

    fn solve_algebraic_newton_delta(
        &self,
        block_index: usize,
        system: ScaledNewtonSystem<'_>,
    ) -> Option<Vec<f64>> {
        self.runtime
            .scalar
            .algebraic_newton_caches
            .get(block_index)
            .map_or_else(
                || crate::runtime::projection::scaled_newton_delta(system),
                |cache| {
                    crate::runtime::projection::scaled_newton_delta_with_cache(
                        system,
                        &mut cache.borrow_mut(),
                    )
                },
            )
    }

    fn implicit_target_assignment_is_exact(&self, row_idx: usize, target_y_index: usize) -> bool {
        self.runtime
            .scalar
            .implicit_scalar_rhs
            .source()
            .row_output_position(row_idx)
            .is_some_and(|(program_idx, output_offset)| {
                self.runtime
                    .scalar
                    .implicit_scalar_rhs
                    .source()
                    .certifies_exact_target_assignment_output(
                        program_idx,
                        output_offset,
                        target_y_index,
                    )
            })
    }

    fn variable_name_for_y_index(&self, y_index: usize) -> Option<String> {
        self.runtime.model.problem.solver_name(y_index)
    }

    fn variable_scale_for_y_index(&self, y_index: usize) -> f64 {
        self.runtime.solver_variable_scale(y_index)
    }
}

impl AlgebraicProjectionModel for InitialProjectionModel<'_> {
    fn eval_initial_residual(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        rows: Option<&[usize]>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        // An initialization row observes the simultaneous continuous system at
        // the initial instant (MLS 3.6 §8.6), never the declaration seeds of
        // algebraic/output coordinates.  Refresh those derived coordinates on
        // an evaluation-local view: rows that the projection can solve remain
        // the only writers of `y`, while the complete-residual certificate sees
        // the values the continuous equations actually determine.
        let settled = self
            .refreshes_algebraic_reads
            .then(|| {
                let blocks =
                    rows.and_then(|rows| self.runtime.settled_execution_blocks_read_by(rows));
                self.settled_initial_coordinates(y, p, t, blocks)
            })
            .transpose()?;
        let (residual_y, residual_p) = match &settled {
            Some(point) => (point.y.as_slice(), point.p.as_slice()),
            None => (y, p),
        };
        admitted_output_call(
            &self.runtime.scalar.compiled_output_scratch,
            out,
            |output| {
                self.runtime.scalar.initial_scalar_residual.eval_compact(
                    RowEvalPoint {
                        y: residual_y,
                        p: residual_p,
                        t,
                    },
                    self.runtime.row_eval_context(),
                    output,
                )
            },
        )
    }

    fn initial_coordinate_constraint(&self, row: usize) -> Option<usize> {
        self.runtime
            .scalar
            .initial_coordinate_constraints
            .get(row)
            .copied()
            .flatten()
    }

    fn steady_state_projection(&self) -> Option<&SteadyStateProjection> {
        self.runtime.scalar.steady_state_projection.as_ref()
    }

    fn initial_scales_repeatable(&self) -> bool {
        self.runtime.scalar.initial_scales_repeatable
    }

    fn initial_residual_len(&self) -> usize {
        self.runtime.scalar.initial_scalar_residual.source().len()
    }

    fn initial_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        self.runtime
            .model
            .problem
            .initialization
            .row_targets()
            .get(row_idx)
            .copied()
            .flatten()
    }

    fn initial_projection_block_structure(
        &self,
        block_index: usize,
    ) -> Option<&solve::ColoredJacobianStructure> {
        self.runtime
            .scalar
            .initialization_structural
            .projection()
            .get(block_index)
    }

    fn initial_row_role(&self, row_idx: usize) -> Option<solve::InitializationRowRole> {
        self.runtime
            .model
            .problem
            .initialization
            .row_roles()
            .get(row_idx)
            .copied()
    }

    fn eval_initial_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        rows: Option<&[usize]>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        if self.refreshes_algebraic_reads {
            let point = self.initial_tangent_point((y, p, t), v.len(), rows)?;
            return self.eval_settled_tangent_jacobian_v(&point, v, out);
        }
        self.eval_partial_initial_jacobian_v(y, p, t, v, out)
    }

    /// Every direction reads the same settled view, so prepare it once.
    fn eval_initial_products(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        seed_len: usize,
        directions: InitialDirections<'_>,
        sink: &mut InitialProductSink<'_>,
    ) -> Result<(), RuntimeSolveError> {
        let lens = (seed_len, self.initial_residual_len());
        if !self.refreshes_algebraic_reads || directions.is_empty() {
            return directions.evaluate(
                lens,
                |seed, out| self.eval_initial_jacobian_v(y, p, t, seed, directions.rows(), out),
                sink,
            );
        }
        let mut point = self.initial_tangent_point((y, p, t), seed_len, directions.rows())?;
        if directions.count() >= MIN_SHARING_DIRECTIONS {
            let untouched = self
                .runtime
                .untouched_initial_blocks(&point, self.settle())?;
            point.untouched = Some(untouched);
        }
        directions.evaluate(
            lens,
            |seed, out| self.eval_settled_tangent_jacobian_v(&point, seed, out),
            sink,
        )
    }

    fn eval_initial_target_value(
        &self,
        output_index: usize,
        target_y_index: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        if self.refreshes_algebraic_reads {
            return Ok(None);
        }
        let Some(row_idx) = self
            .runtime
            .scalar
            .initial_scalar_residual
            .source()
            .single_output_row_for_output_index(output_index)
        else {
            return Ok(None);
        };
        if let Some(queries) = self.runtime.scalar.compiled_targets(true) {
            return queries.call(
                (row_idx, 0, target_y_index),
                (y, p, t),
                self.runtime.row_eval_context(),
            );
        }
        let Some(reference) = self.runtime.scalar.initial_scalar_residual.reference() else {
            return Ok(None);
        };
        reference.eval_target_assignment_row_unchecked_with_context(
            row_idx,
            target_y_index,
            RowEvalPoint { y, p, t },
            self.runtime.row_eval_context(),
        )
    }

    fn eval_initial_residual_row(
        &self,
        output_index: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        if self.refreshes_algebraic_reads {
            return Ok(None);
        }
        let Some(row_idx) = self
            .runtime
            .scalar
            .initial_scalar_residual
            .source()
            .single_output_row_for_output_index(output_index)
        else {
            return Ok(None);
        };
        self.runtime
            .scalar
            .initial_scalar_residual
            .eval_output(
                (row_idx, 0),
                RowEvalPoint { y, p, t },
                self.runtime.row_eval_context(),
            )
            .map(Some)
    }
}

impl InitialProjectionModel<'_> {
    /// Construct the simultaneous initialization view seen by residual rows.
    ///
    /// Parameter bindings and other construction-issued initialization updates
    /// are part of the same MLS §8.6 system as the continuous algebraics. A
    /// projection probe therefore has to re-apply those updates to its local
    /// parameter vector before refreshing algebraics; otherwise an outer
    /// `fixed=false` parameter can move while a nested bound parameter remains
    /// at its declaration seed, making the residual spuriously insensitive.
    ///
    /// With `blocks` (positions in the algebraic refresh's simultaneous plan,
    /// the construction-issued read cone of the rows being evaluated, see
    /// [`ScalarExecutionView::settled_blocks_read_by`]), only those blocks are
    /// reconstructed. The cone is closed over the blocks it reads, so the rows
    /// see exactly the values the complete view gives them, while a block
    /// outside it that is undefined at the point (an enthalpy `h` of
    /// `H = m*h` at a startless zero mass `m`, before the block that projects
    /// `m` has run) never fails their evaluation.
    ///
    /// The view is a function of `(y, p)`, so its algebraics are refreshed
    /// certified (`converged_correction`). A refresh that settles a block once
    /// its residual meets tolerance keeps the warm start for every input change
    /// that stays inside the tolerance band, so the outer Newton would see a
    /// residual that does not move with its step (as wide as the outer `tol`)
    /// while the tangent below assumes the algebraics follow it.
    fn settled_initial_coordinates(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        blocks: Option<Vec<usize>>,
    ) -> Result<Rc<Coordinates>, RuntimeSolveError> {
        let point = RowEvalPoint { y, p, t };
        let subset = blocks.map(|blocks| self.selected_blocks(blocks));
        self.settled_view(point, subset.as_ref())
    }

    fn settle_at(
        &self,
        RowEvalPoint { y, p, t }: RowEvalPoint<'_>,
        subset: Option<&SelectedBlocks>,
    ) -> Result<Coordinates, RuntimeSolveError> {
        let mut settled_y = y.to_vec();
        let mut settled_p = p.to_vec();
        for pass in 0..self.max_iters {
            let changed = self.runtime.apply_initialization_updates(
                &mut settled_y,
                &mut settled_p,
                t,
                self.tol,
                self.max_iters,
            )?;
            // The previous pass certified this exact view. With no bit
            // changes from either update set, its certificate still holds.
            if pass > 0 && !changed {
                return Ok(Coordinates {
                    y: settled_y,
                    p: settled_p,
                });
            }
            match subset {
                Some(selected) => self.runtime.refresh_algebraic_block_subset(
                    selected.plan(),
                    t,
                    &mut settled_y,
                    &settled_p,
                    (self.tol, self.max_iters),
                )?,
                None => self.runtime.refresh_settled_initial_algebraics(
                    t,
                    &mut settled_y,
                    &settled_p,
                    (self.tol, self.max_iters),
                )?,
            }
        }
        Err(RuntimeSolveError::ProjectionNotConverged {
            message: format!("initial residual evaluation view did not converge at t={t}"),
            non_finite: false,
        })
    }

    /// Prepare the derivative of the initialization residual after the
    /// simultaneous continuous algebraics have been reconstructed.
    ///
    /// The compiled residual JVP differentiates stored coordinates and so
    /// cannot see `d settled(y, p) / d(y, p)`. The direction is carried through
    /// the fixed point that settles the view ([`ScalarExecutionView::settled_initial_tangent`])
    /// and the residual JVP then reads that tangent at the settled point.
    ///
    /// With `rows`, only those rows' entries are needed, so the tangent carries
    /// the direction through only the algebraic blocks they read
    /// ([`ScalarExecutionView::settled_blocks_read_by`]). A block outside that set
    /// cannot move them, and linearizing it anyway would refuse the whole
    /// derivative wherever that block alone is singular.
    fn initial_tangent_point(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        seed_len: usize,
        rows: Option<&[usize]>,
    ) -> Result<InitialTangentPoint, RuntimeSolveError> {
        check_total_seed_len(y, p, seed_len)?;
        let execution = rows.and_then(|rows| self.runtime.settled_execution_blocks_read_by(rows));
        let coordinates = self.settled_initial_coordinates(y, p, t, execution)?;
        let subset = rows
            .and_then(|rows| self.runtime.settled_blocks_read_by(rows))
            .map(|blocks| self.selected_blocks(blocks));
        Ok(InitialTangentPoint {
            coordinates,
            t,
            subset,
            untouched: None,
        })
    }

    /// Carry one direction through the settled view and evaluate the residual there.
    fn eval_settled_tangent_jacobian_v(
        &self,
        point: &InitialTangentPoint,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let seed = self
            .runtime
            .settled_initial_tangent(point, v, self.settle())?;
        self.eval_partial_initial_jacobian_v(
            &point.coordinates.y,
            &point.coordinates.p,
            point.t,
            &seed,
            out,
        )
    }

    /// The initialization residual's JVP in the stored coordinates.
    fn eval_partial_initial_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        admitted_output_call(
            &self.runtime.scalar.compiled_output_scratch,
            out,
            |output| {
                self.runtime.scalar.initial_residual_jacobian_v.eval(
                    solve_eval::JacobianEvalInputs { y, p, t, seed: v },
                    self.runtime.row_eval_context(),
                    output,
                )
            },
        )
    }
}

impl ScalarExecutionView<'_> {
    /// The initialization residual's directional derivative along `v` (over
    /// `[solver-y | parameter]`) at `(y, p, t)`, as the initialization
    /// projection forms it: through the settled view when a row reads a
    /// continuous algebraic, in the stored coordinates otherwise.
    pub fn eval_initial_residual_jacobian_v(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        settle: AlgebraicSettle,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        InitialProjectionModel::new(*self, settle).eval_initial_jacobian_v(y, p, t, v, None, out)
    }

    /// [`Self::eval_initial_residual_jacobian_v`] along each unit direction
    /// `columns[k]` of `[solver-y | parameter]`, into `out[k]`, preparing the
    /// point once for every column as the initialization projection's block
    /// Jacobian does.
    pub fn eval_initial_residual_jacobian_columns(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        settle: AlgebraicSettle,
        columns: &[usize],
        out: &mut [Vec<f64>],
    ) -> Result<(), RuntimeSolveError> {
        InitialProjectionModel::new(*self, settle).eval_initial_products(
            (y, p, t),
            y.len() + p.len(),
            InitialDirections::units(columns),
            &mut |column, jvp| {
                out[column].copy_from_slice(jvp);
                Ok(())
            },
        )
    }

    /// The initialization update rows' directional derivative along `v` (over
    /// `[solver-y | parameter]`) at `(y, p, t)`: one entry per update target, in
    /// target order.
    pub fn eval_initialization_update_jacobian_v(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let Some(block) = &self.model.artifacts.initialization.update_jacobian_v else {
            return Err(RuntimeSolveError::DirectionalDerivativeUnavailable {
                reason: "an initialization update row has no directional derivative".to_string(),
            });
        };
        let seed_len = (y.len() + p.len()).max(
            self.scalar
                .implicit_jacobian_v
                .source()
                .requirements()
                .seed_len,
        );
        let mut seed = vec![0.0; seed_len];
        let copied = v.len().min(seed_len);
        seed[..copied].copy_from_slice(&v[..copied]);
        self.eval_initial_update_jacobian(
            block,
            JacobianEvalInputs {
                y,
                p,
                t,
                seed: &seed,
            },
            out,
        )
    }

    fn eval_initial_update_jacobian(
        &self,
        source: &solve::ScalarProgramBlock,
        inputs: JacobianEvalInputs<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        if let Some(code) = self.scalar.compiled_initial_update_jacobian() {
            return code
                .call(
                    inputs.y,
                    inputs.p,
                    inputs.t,
                    inputs.seed,
                    self.model.external_tables.as_slice(),
                    out,
                )
                .map_err(|error| {
                    admitted_compiled_error(
                        "initial update Jacobian",
                        source.program_spans(),
                        error,
                    )
                });
        }
        solve_eval::eval_scalar_program_block_with_context(
            source,
            inputs.y,
            inputs.p,
            inputs.t,
            RowEvalContext {
                seed: Some(inputs.seed),
                ..self.row_eval_context()
            },
            out,
        )
        .map_err(Into::into)
    }

    /// Whether an initialization row reads a continuous algebraic, so the
    /// projection evaluates the rows on the settled view.
    fn initial_rows_read_settled_view(&self) -> bool {
        self.model
            .problem
            .initialization
            .row_roles()
            .iter()
            .any(|role| {
                matches!(
                    role,
                    solve::InitializationRowRole::UnownedCoordinate(
                        solve::InitializationCoordinateKind::Algebraic
                    ) | solve::InitializationRowRole::SolvedThroughAlgebraicRefresh
                        | solve::InitializationRowRole::SurplusAlgebraicCheck
                )
            })
            || execution_cones_need_settlement(self.scalar.settled_execution_read_cones.as_deref())
    }

    /// Positions, in the algebraic refresh's simultaneous plan, of the blocks
    /// the initialization rows `rows` read: the union of their construction-
    /// issued cones. `None` when every block is needed.
    pub(super) fn settled_blocks_read_by(&self, rows: &[usize]) -> Option<Vec<usize>> {
        blocks_read_by(self.scalar.settled_read_cones.as_deref()?, rows)
    }

    /// Primal settlement also executes guards and unused checked call results.
    pub(super) fn settled_execution_blocks_read_by(&self, rows: &[usize]) -> Option<Vec<usize>> {
        blocks_read_by(self.scalar.settled_execution_read_cones.as_deref()?, rows)
    }

    /// The blocks at `blocks` (positions in the algebraic refresh's
    /// simultaneous plan) as a plan of their own, in plan order, with each
    /// block's index among the continuous structural projection blocks.
    fn refresh_block_subset(
        &self,
        blocks: &[usize],
    ) -> (solve::AlgebraicProjectionPlan, Vec<usize>) {
        let refresh = &self.scalar.algebraic_refresh;
        let plan = solve::AlgebraicProjectionPlan {
            blocks: (blocks
                .iter()
                .map(|&block| refresh.simultaneous_plan.blocks.scalar_blocks()[block].clone())
                .collect::<Vec<_>>())
            .into(),
        };
        let indices = blocks
            .iter()
            .map(|&block| refresh.simultaneous_block_indices[block])
            .collect();
        (plan, indices)
    }

    /// Reconstruct every algebraic of the settled initialization view in
    /// `solver_y`, the complete view a residual row or a delayed value reads.
    /// Certified, so the view is a function of the point
    /// ([`InitialProjectionModel::settled_initial_coordinates`]).
    pub(super) fn refresh_settled_initial_algebraics(
        &self,
        t: f64,
        solver_y: &mut [f64],
        params: &[f64],
        (tol, max_iters): (f64, usize),
    ) -> Result<(), RuntimeSolveError> {
        self.refresh_algebraic_and_output_slots_certified(t, solver_y, params, tol, max_iters)
    }

    /// Reconstruct the coordinates of a subset of the algebraic refresh
    /// ([`Self::refresh_block_subset`]) in `solver_y`, by projecting its blocks
    /// in plan order; coordinates outside the subset keep their values.
    /// Certified, as the complete view is
    /// ([`Self::refresh_settled_initial_algebraics`]).
    fn refresh_algebraic_block_subset(
        &self,
        (plan, block_indices): (&solve::AlgebraicProjectionPlan, &[usize]),
        t: f64,
        solver_y: &mut [f64],
        params: &[f64],
        (tol, max_iters): (f64, usize),
    ) -> Result<(), RuntimeSolveError> {
        let projection_model = RefreshProjectionModel {
            runtime: *self,
            seed_linearizations: None,
            #[cfg(test)]
            plan,
            block_indices,
            plan_validated: false,
            jacobian_v: ProjectionJacobian::SolverY(
                &self.scalar.implicit_projection_scalar_jacobian_v,
            ),
        };
        crate::runtime::projection::project_algebraics_with_plan_certified(
            &projection_model,
            plan,
            solver_y,
            crate::runtime::projection::AlgebraicProjectionArgs {
                parameters: params,
                time: t,
                state_count: self.state_count,
                tolerance: tol,
            },
            max_iters,
        )
    }

    /// The zero direction of [`Self::settled_initial_tangent`] at `point`,
    /// for the directions that share it. The update rows are left out: they
    /// may draw at random or warn, which only a direction itself may do.
    fn untouched_initial_blocks(
        &self,
        point: &InitialTangentPoint,
        settle: AlgebraicSettle,
    ) -> Result<UntouchedBlocks, RuntimeSolveError> {
        self.untouched_blocks(
            self.initial_tangent_plan(point),
            point.linearization(settle),
            &point.coordinates.y,
            self.zero_initial_tangent(point),
        )
    }

    fn zero_initial_tangent(&self, point: &InitialTangentPoint) -> Vec<f64> {
        let coordinates = point.coordinates.y.len() + point.coordinates.p.len();
        let jacobian_v = self.scalar.implicit_jacobian_v.source();
        vec![0.0; coordinates.max(jacobian_v.requirements().seed_len)]
    }

    fn initial_tangent_plan<'p>(
        &'p self,
        point: &'p InitialTangentPoint,
    ) -> (&'p solve::AlgebraicProjectionPlan, &'p [usize]) {
        let refresh = &self.scalar.algebraic_refresh;
        match &point.subset {
            Some(selected) => selected.plan(),
            None => (
                &refresh.simultaneous_plan,
                refresh.simultaneous_block_indices.as_slice(),
            ),
        }
    }

    /// Write the update rows' tangents along `seed` into it; whether any
    /// entry changed.
    fn apply_update_tangents(
        &self,
        point: &InitialTangentPoint,
        seed: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let targets = self.model.problem.initialization.update_targets();
        if targets.is_empty() {
            return Ok(false);
        }
        let Some(block) = &self.model.artifacts.initialization.update_jacobian_v else {
            return Err(RuntimeSolveError::DirectionalDerivativeUnavailable {
                reason: "an initialization update row has no directional derivative".to_string(),
            });
        };
        let Coordinates { y, p } = &*point.coordinates;
        let mut values = vec![0.0; targets.len()];
        let inputs = JacobianEvalInputs {
            y,
            p,
            t: point.t,
            seed,
        };
        self.eval_initial_update_jacobian(block, inputs, &mut values)?;
        Ok(write_update_tangents(targets, &values, y.len(), seed))
    }

    /// The tangent along `v` (over `[solver-y | parameter]`) of the settled
    /// initialization view at its settled point `(y, p)`.
    ///
    /// The view alternates the initialization updates and the algebraic
    /// refresh until the updates stop changing, so its tangent is the fixed
    /// point of the same alternation, linearized: the update rows' JVP writes
    /// the tangents of their targets, and the refresh's seed linearization
    /// writes the tangents of every coordinate it solves, pass after pass
    /// until the update tangents stop changing. Only the point's selected
    /// blocks of the refresh plan carry the direction.
    fn settled_initial_tangent(
        &self,
        point: &InitialTangentPoint,
        v: &[f64],
        settle: AlgebraicSettle,
    ) -> Result<Vec<f64>, RuntimeSolveError> {
        let mut seed = self.zero_initial_tangent(point);
        seed[..v.len()].copy_from_slice(v);
        for pass in 0..settle.max_iters {
            let changed = self.apply_update_tangents(point, &mut seed)?;
            // The updates left the seed exactly as the last refresh wrote it.
            // A refresh clears its blocks' entries and solves them again from
            // the rest of the seed, so it would write the same bits.
            if pass > 0 && !changed {
                return Ok(seed);
            }
            self.seed_refresh_blocks(
                self.initial_tangent_plan(point),
                point.linearization(settle),
                &point.coordinates.y,
                &mut seed,
                point.untouched.as_ref(),
            )?;
        }
        Err(RuntimeSolveError::solve_ir(format!(
            "initial residual tangent did not converge at t={}",
            point.t
        )))
    }
}

fn execution_cones_need_settlement(cones: Option<&[Box<[usize]>]>) -> bool {
    cones.is_none_or(|cones| cones.iter().any(|cone| !cone.is_empty()))
}

fn blocks_read_by(cones: &[Box<[usize]>], rows: &[usize]) -> Option<Vec<usize>> {
    let mut blocks = Vec::new();
    for &row in rows {
        blocks.extend_from_slice(cones.get(row)?);
    }
    blocks.sort_unstable();
    blocks.dedup();
    Some(blocks)
}

/// Per initialization residual row, the positions in `plan` of the algebraic
/// refresh blocks the row reads directly or through other blocks, closed over
/// the canonical primal value dependencies, issued once when the runtime is
/// built. `None` when a block Jacobian must carry its direction through every
/// block: an update row reads an algebraic slot,
/// so the updates' tangents may carry any block's.
pub(super) fn settled_read_cones(
    model: &solve::SolveModel,
    residual: &solve::ScalarProgramBlock,
    implicit: &solve::ScalarProgramBlock,
    plan: &solve::AlgebraicProjectionPlan,
) -> Result<Option<InitialReadCones>, EvalSolveError> {
    settled_cones(model, residual, implicit, plan, false)
}

/// Outcome-cache settlement uses execution reads, while tangent propagation
/// keeps the separate value-read cones. Both retain the issued block order.
pub(super) fn settled_execution_read_cones(
    model: &solve::SolveModel,
    residual: &solve::ScalarProgramBlock,
    implicit: &solve::ScalarProgramBlock,
    plan: &solve::AlgebraicProjectionPlan,
) -> Result<Option<InitialReadCones>, EvalSolveError> {
    settled_cones(model, residual, implicit, plan, true)
}

fn settled_cones(
    model: &solve::SolveModel,
    residual: &solve::ScalarProgramBlock,
    implicit: &solve::ScalarProgramBlock,
    plan: &solve::AlgebraicProjectionPlan,
    execution: bool,
) -> Result<Option<InitialReadCones>, EvalSolveError> {
    if updates_read_algebraic_slots(model) {
        return Ok(None);
    }
    let residual_reads = row_reads(
        residual,
        model.problem.initialization.residual().len()?,
        execution,
    )?;
    let implicit_reads = row_reads(
        implicit,
        model.problem.continuous.implicit_rhs.len()?,
        execution,
    )?;
    for block in plan.blocks.scalar_blocks() {
        for &row in &block.rows {
            if implicit.output_position(row).is_none() {
                return Err(EvalSolveError::InvalidRow {
                    message: "an initial read cone requests an unproduced continuous equation"
                        .into(),
                    span: implicit.first_source_span(),
                });
            }
        }
    }
    Ok(Some(read_cones(
        &residual_reads,
        &implicit_reads,
        plan.blocks.scalar_blocks(),
        implicit.first_source_span(),
    )?))
}

/// Route value reads through the checked output placement (test oracle).
#[cfg(test)]
fn primal_row_reads(
    block: &solve::ScalarProgramBlock,
    row_count: usize,
) -> Result<Vec<solve::IndexIntervals>, EvalSolveError> {
    row_reads(block, row_count, false)
}

/// Each row's solver-Y reads, held as intervals. A tensor load or a program's
/// execution obligations cover whole ranges, and the cone sweep needs only
/// membership and union, so the footprint follows the reads' structure rather
/// than their cardinality (#683: one set per output grew with the grid squared).
fn row_reads(
    block: &solve::ScalarProgramBlock,
    row_count: usize,
    execution: bool,
) -> Result<Vec<solve::IndexIntervals>, EvalSolveError> {
    let mut rows = vec![solve::IndexIntervals::default(); row_count];
    for (program_index, program) in block.programs().iter().enumerate() {
        let span = block.program_span(program_index);
        let error = || EvalSolveError::InvalidRow {
            message: "initial primal read projection disagrees with its checked output placement"
                .into(),
            span,
        };
        let dependencies = if execution {
            solve::StructuralPattern::derive_output_execution_y_dependency_ranges(program, span)
                .map(|outputs| {
                    outputs
                        .into_iter()
                        .map(std::sync::Arc::unwrap_or_clone)
                        .collect::<Vec<_>>()
                })
        } else {
            solve::StructuralPattern::derive_output_y_dependencies(program, span).map(|outputs| {
                outputs
                    .into_iter()
                    .map(solve::IndexIntervals::of)
                    .collect::<Vec<_>>()
            })
        }
        .map_err(|failure| EvalSolveError::InvalidRow {
            message: failure.to_string(),
            span,
        })?;
        let ordinals = block
            .program_output_ordinals(program_index)
            .ok_or_else(error)?;
        if ordinals.len() != dependencies.len() {
            return Err(error());
        }
        for (ordinal, reads) in ordinals.zip(dependencies) {
            let output = block.output_index_at(ordinal).ok_or_else(error)?;
            let destination = rows.get_mut(output).ok_or_else(error)?;
            *destination = destination.union(&reads);
        }
    }
    Ok(rows)
}

/// [`settled_read_cones`] over primal solver-Y dependencies, with one entry per
/// initialization or continuous equation rather than scalar program number.
fn read_cones(
    residual: &[solve::IndexIntervals],
    implicit: &[solve::IndexIntervals],
    blocks: &[solve::AlgebraicProjectionBlock],
    source_span: Option<Span>,
) -> Result<Box<[Box<[usize]>]>, EvalSolveError> {
    residual
        .iter()
        .map(|dependencies| {
            let mut read = dependencies.clone();
            let mut needed = vec![false; blocks.len()];
            // Plan order puts most readers after the blocks they read, so a
            // sweep from the last block back usually closes the set in one
            // pass; the loop stops at the first pass that adds no block.
            while add_blocks_read(blocks, implicit, &mut read, &mut needed, source_span)? {}
            Ok((0..blocks.len())
                .filter(|&position| needed[position])
                .collect())
        })
        .collect()
}

/// One sweep, last block first, marking every block that solves a coordinate
/// in `read` and adding the columns its rows read; whether any block was added.
fn add_blocks_read(
    blocks: &[solve::AlgebraicProjectionBlock],
    implicit: &[solve::IndexIntervals],
    read: &mut solve::IndexIntervals,
    needed: &mut [bool],
    source_span: Option<Span>,
) -> Result<bool, EvalSolveError> {
    let mut grew = false;
    for (position, block) in blocks.iter().enumerate().rev() {
        let solves_a_read = block.y_indices.iter().any(|&y| read.contains(y));
        if needed[position] || !solves_a_read {
            continue;
        }
        needed[position] = true;
        grew = true;
        for &row in &block.rows {
            let dependencies = implicit
                .get(row)
                .ok_or_else(|| EvalSolveError::InvalidRow {
                    message: "an initial read cone references an absent continuous equation".into(),
                    span: source_span,
                })?;
            *read = read.union(dependencies);
        }
    }
    Ok(grew)
}

/// Write the update rows' tangents `values` into the seed entries of their
/// `targets` (parameters follow the `y_len` solver coordinates); whether any
/// entry changed.
pub(super) fn write_update_tangents(
    targets: &[solve::ScalarSlot],
    values: &[f64],
    y_len: usize,
    seed: &mut [f64],
) -> bool {
    let mut changed = false;
    for (target, value) in targets.iter().zip(values.iter().copied()) {
        let index = match *target {
            solve::ScalarSlot::Y { index, .. } => index,
            solve::ScalarSlot::P { index, .. } => y_len + index,
            solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => continue,
        };
        if seed[index].to_bits() != value.to_bits() {
            seed[index] = value;
            changed = true;
        }
    }
    changed
}

impl ScalarExecutionView<'_> {
    /// Project the initialization unknowns, sweeping the homotopy continuation
    /// parameter when the model has a solve for it to steer.
    ///
    /// The sweep drives exactly the solves named by the runtime's certified
    /// `InitialContinuationCoverage`: the initialization projection plan and —
    /// whenever that coverage includes implicit rows — the algebraic refresh.
    /// The algebraic refresh has to run *inside* the sweep because that is where
    /// the Solve lowering parks a `homotopy(...)` written in an `equation`
    /// section; refreshing only after the sweep leaves the algebraic solve to
    /// pick a root from a cold guess, which is how
    /// `Modelica.Electrical.Analog.Examples.OpAmps.SignalGenerator` settled onto
    /// the trivial all-zero equilibrium instead of the ±15 V branch the
    /// simplified expression selects.
    ///
    /// When the coverage names no steered solve — every λ read sits in a
    /// derivative, discrete, or unowned initialization row — there is nothing to
    /// sweep and λ stays at its seeded `1.0`, so those rows evaluate to `actual`
    /// (MLS 3.6 §3.7.4.3's trivial implementation).
    pub fn project_initial_variables(
        &self,
        y: &mut [f64],
        p: &mut [f64],
        t: f64,
        tol: f64,
        max_iters: usize,
    ) -> Result<(), RuntimeSolveError> {
        let drives_algebraic_refresh = self
            .scalar
            .initial_continuation
            .as_ref()
            .is_some_and(InitialContinuationCoverage::drives_algebraic_refresh);
        let plan = self.model.problem.initialization.projection_plan();
        let homotopy_parameter_index = self
            .scalar
            .initial_continuation
            .as_ref()
            .and_then(InitialContinuationCoverage::sweep_parameter_index);
        let bindings_only = homotopy_parameter_index.is_none() && !plan.iterates_discretes;
        project_initial_variables_with_homotopy(
            InitialHomotopySystem {
                model: &InitialProjectionModel::new(*self, AlgebraicSettle { tol, max_iters }),
                t,
                plan,
                homotopy_parameter_index,
                tol,
                max_iters,
            },
            y,
            p,
            |y, p| {
                if bindings_only {
                    // The uniterated path must bind discrete values before an
                    // algebraic reads them. Relation memory belongs to the
                    // outer initialization settle after projection (#468).
                    self.apply_initial_bindings_until_stable(y, p, t, max_iters)?;
                    return Ok(());
                }
                if drives_algebraic_refresh {
                    self.refresh_algebraic_and_output_slots_certified(t, y, p, tol, max_iters)?;
                } else {
                    self.refresh_event_dependency_slots_certified(t, y, p, tol, max_iters)?;
                }
                let roots = self.eval_root_conditions_from_solver_y(t, y, p)?;
                self.update_root_relation_memory_from_values(&roots, p, &[])?;
                self.apply_runtime_assignments_until_stable(y, p, t, tol, max_iters)?;
                Ok(())
            },
        )
    }

    /// Settle the complete initialization system, including direct
    /// initialization updates such as generated condition-memory equations.
    ///
    /// Updates run once before projection so the first residual evaluation sees
    /// the initial-time branch, then again afterward because a condition may
    /// depend on a projected algebraic. All solver backends use this shared
    /// fixed-point so state and zero-state models observe identical MLS §8.6
    /// initialization semantics.
    pub fn settle_initialization_system(
        &self,
        y: &mut [f64],
        p: &mut [f64],
        t: f64,
        tol: f64,
        max_iters: usize,
    ) -> Result<(), RuntimeSolveError> {
        // MLS 3.6 §8.6 solves the continuous equations, the initial equations,
        // and the `fixed = false` parameters as one simultaneous system, so a
        // parameter update that reads an algebraic coordinate must observe the
        // value the continuous equations determine, not the algebraic's
        // declaration seed. When an initialization update row reads such a
        // coordinate, reconstruct the algebraics into the coordinate vector
        // after the projection has settled the states each pass, before the
        // update rows re-read them; otherwise a `fixed = false` parameter whose
        // definition depends on an algebraic solved by a nonlinear block (never
        // reconstructed as an explicit assignment) freezes at the branch the
        // seed selects instead of the branch the initialized geometry selects.
        let refresh_algebraics_for_updates = self.initialization_updates_read_algebraic_slots();
        // A discrete equation the initial inputs fix (`k2 = k`) holds before the
        // first algebraic refresh reads its target (`y = p[k2]`).
        self.apply_initial_seed_rows(y, p, t)?;
        let delays_read_algebraics = self.initial_delays_read_algebraic_slots();
        for _ in 0..max_iters {
            // MLS 3.6 §3.7.2 defines delay(u, ...) = u throughout
            // initialization. The delayed-value P slots are runtime storage,
            // so keep them synchronized with the current initialization
            // coordinate before either updates or residuals observe them.
            self.refresh_initial_delay_values(t, y, p, (tol, max_iters), delays_read_algebraics)?;
            self.apply_initialization_updates(y, p, t, tol, max_iters)?;
            self.project_initial_variables(y, p, t, tol, max_iters)?;
            // Projection can move a delay source. Refresh its identity value
            // before deciding that the coupled initialization fixed point has
            // converged; otherwise declaration starts can leak into the first
            // event even though the source itself was settled correctly.
            let before_delay_refresh = p.to_vec();
            self.refresh_initial_delay_values(t, y, p, (tol, max_iters), delays_read_algebraics)?;
            let delay_changed = crate::runtime_values_changed(&before_delay_refresh, p, tol);
            if refresh_algebraics_for_updates {
                self.refresh_algebraic_and_output_slots(t, y, p, tol, max_iters)?;
            }
            // A relation reads its event memory between events; at the
            // initialization instant that memory must be the relation evaluated
            // at the solution itself (MLS 3.7 §8.6, every equation holds at
            // once), so a change sends the projection round again.
            let relations_changed =
                self.refresh_initial_relation_memory(t, y, p, tol, max_iters)?;
            let update_changed = self.apply_initialization_updates(y, p, t, tol, max_iters)?;
            if !delay_changed && !update_changed && !relations_changed {
                return Ok(());
            }
        }
        Err(RuntimeSolveError::solve_ir(format!(
            "initial algebraic/update projection did not converge at t={t}"
        )))
    }
}

impl SolveRuntime {
    /// Whether a delay channel reads an algebraic or output solver slot
    /// (`SolveDelayPartition::reads_solver_slots_from`).
    fn initial_delays_read_algebraic_slots(&self) -> bool {
        self.has_delay_channels()
            && self.model.problem.events.delays.reads_solver_slots_from(
                self.model.state_scalar_count(),
                self.model.problem.solve_layout.solver_scalar_count(),
            )
    }

    /// `refresh_delay_values` while initializing: every delayed value is its
    /// source (MLS 3.6 §3.7.2). A source that reads an algebraic reads it on
    /// the coordinate the continuous equations determine (§8.6), the
    /// algebraic refresh applied to a copy of `y`, as a residual row's settled
    /// view does; the stored algebraic is only the projection's seed.
    fn refresh_initial_delay_values(
        &self,
        t: f64,
        y: &[f64],
        p: &mut [f64],
        (tol, max_iters): (f64, usize),
        reads_algebraics: bool,
    ) -> Result<(), RuntimeSolveError> {
        if !reads_algebraics {
            self.refresh_delay_values(t, y, p)?;
            return Ok(());
        }
        let mut settled = y.to_vec();
        self.scalar_execution()?
            .refresh_settled_initial_algebraics(t, &mut settled, p, (tol, max_iters))?;
        self.refresh_delay_values(t, &settled, p)?;
        Ok(())
    }
}

/// Whether an initialization update row of `model` reads an algebraic slot.
pub(super) fn updates_read_algebraic_slots(model: &solve::SolveModel) -> bool {
    let state_count = model.state_scalar_count();
    model
        .problem
        .initialization
        .update_rhs()
        .programs()
        .iter()
        .any(|ops| program_reads_algebraic_slots(ops, state_count))
}

/// Nested regions read the same solver vector as their enclosing program.
/// Reuse the canonical Solve walker for scalar and compact Map update queries.
pub(super) fn program_reads_algebraic_slots(ops: &[solve::LinearOp], state_count: usize) -> bool {
    struct Reads {
        state_count: usize,
        found: bool,
    }
    impl solve::visitor::SolveVisitor for Reads {
        type Error = std::convert::Infallible;

        fn visit_linear_op(
            &mut self,
            _kind: solve::visitor::LinearOpSliceKind,
            _index: usize,
            op: &solve::LinearOp,
        ) -> Result<(), Self::Error> {
            self.found |= reads_algebraic_slot(op, self.state_count);
            Ok(())
        }
    }
    let mut reads = Reads {
        state_count,
        found: false,
    };
    let kind = solve::visitor::LinearOpSliceKind::ScalarProgram {
        program_index: 0,
        span: None,
    };
    let Ok(()) = solve::visitor::walk_linear_op_slice(&mut reads, kind, ops);
    reads.found
}

fn reads_algebraic_slot(op: &solve::LinearOp, state_count: usize) -> bool {
    match op {
        solve::LinearOp::LoadY { index, .. } => *index >= state_count,
        solve::LinearOp::TensorLoad {
            input: solve::TensorInputKind::Y,
            input_start,
            count,
            ..
        } => input_start.saturating_add(*count) > state_count,
        _ => false,
    }
}

#[cfg(test)]
mod read_cone_tests {
    use super::*;
    use std::sync::Arc;

    fn reads(rows: &[Vec<usize>]) -> Vec<solve::IndexIntervals> {
        rows.iter()
            .map(|row| solve::IndexIntervals::of(row.iter().copied()))
            .collect()
    }

    fn block(row: usize, y: usize) -> solve::AlgebraicProjectionBlock {
        solve::AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![y],
            ..Default::default()
        }
    }

    #[test]
    fn primal_output_routing_keeps_comparison_control_and_multiple_stores() {
        use solve::LinearOp as Op;
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("primal_read_cone.mo"),
            0,
            1,
        );
        let region = solve::FunctionConditionalProgram::checked(
            0,
            [1],
            [(
                vec![Op::LoadP { dst: 0, index: 0 }, Op::StoreOutput { src: 0 }],
                vec![
                    Op::LoadY { dst: 0, index: 1 },
                    Op::Const { dst: 1, value: 0.0 },
                    Op::Compare {
                        dst: 2,
                        op: solve::CompareOp::Gt,
                        lhs: 0,
                        rhs: 1,
                    },
                    Op::StoreOutput { src: 2 },
                ],
            )],
            vec![Op::Const { dst: 0, value: 0.0 }, Op::StoreOutput { src: 0 }],
        )
        .unwrap();
        let program = solve::ScalarProgramBlock::with_output_indices(
            vec![vec![
                Op::LoadY { dst: 0, index: 2 },
                Op::FunctionConditional {
                    dst_start: 1,
                    capture_start: 1,
                    program: Arc::new(region),
                },
                Op::Binary {
                    dst: 2,
                    op: solve::BinaryOp::Sub,
                    lhs: 0,
                    rhs: 1,
                },
                Op::StoreOutput { src: 2 },
                Op::LoadY { dst: 3, index: 1 },
                Op::StoreOutput { src: 3 },
            ]],
            vec![span],
            vec![2, 0],
        )
        .unwrap();
        let rows = primal_row_reads(&program, 3).unwrap();
        assert_eq!(rows, reads(&[vec![1], vec![], vec![1, 2]]));
        let cones = read_cones(
            &reads(&[vec![2]]),
            &rows,
            &[block(0, 1), block(2, 2)],
            Some(span),
        )
        .unwrap();
        assert_eq!(&*cones[0], &[0, 1]);
        let error = primal_row_reads(&program, 2).unwrap_err();
        assert_eq!(error.source_span(), Some(span));
    }

    /// TwoTanks in miniature over `[m, H, level, h, T]`: block 0 solves `level`
    /// from `m`, block 1 solves `h` from `H = m*h` (singular at `m = 0`), and
    /// block 2 solves `T` from `h`. The level row reads only block 0, so the
    /// singular block is outside its cone; the temperature row reads block 2
    /// and, through it, block 1.
    #[test]
    fn an_unread_singular_block_is_outside_the_level_rows_cone() {
        let implicit = reads(&[vec![0, 2], vec![0, 1, 3], vec![3, 4]]);
        let residual = reads(&[vec![2], vec![4]]);
        let cones = read_cones(
            &residual,
            &implicit,
            &[block(0, 2), block(1, 3), block(2, 4)],
            None,
        )
        .unwrap();
        assert_eq!(&*cones[0], &[0]);
        assert_eq!(&*cones[1], &[1, 2]);
    }

    /// A block that reads a later block of the plan still enters the cone: the
    /// sweep repeats until it adds nothing.
    #[test]
    fn a_block_reading_a_later_block_is_closed_over() {
        let implicit = reads(&[vec![1], vec![2], vec![]]);
        let residual = reads(&[vec![0]]);
        let cones = read_cones(
            &residual,
            &implicit,
            &[block(2, 2), block(0, 0), block(1, 1)],
            None,
        )
        .unwrap();
        assert_eq!(&*cones[0], &[0, 1, 2]);
    }
}

#[cfg(test)]
mod tests {
    use rumoca_core::{BytePos, SourceId, Span};

    use super::*;

    fn test_span() -> Span {
        Span::new(
            SourceId::from_source_name("initial_homotopy_runtime.mo"),
            BytePos(0),
            BytePos(1),
        )
    }

    fn scalar_block(programs: Vec<Vec<solve::LinearOp>>) -> solve::ScalarProgramBlock {
        solve::ScalarProgramBlock::with_source_span(
            programs,
            test_span()
                .require_provenance("initial-projection runtime fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable")
    }

    fn block(programs: Vec<Vec<solve::LinearOp>>) -> solve::ComputeBlock {
        solve::ComputeBlock::from_scalar_program_block(scalar_block(programs))
    }

    #[test]
    fn runtime_initial_projection_finishes_with_actual_homotopy_system() {
        let residual = block(vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::LoadP { dst: 1, index: 0 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ]]);
        let jacobian = block(vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let implicit = block(vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let model = solve::SolveModel {
            problem: solve::SolveProblem {
                layout: crate::fixture_layout::named_y_layout(
                    rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                    vec!["x".to_string()],
                ),
                solve_layout: solve::SolveLayout {
                    state_scalar_count: 1,
                    compiled_parameter_len: 1,
                    initial_homotopy_parameter_index: Some(0),
                    ..Default::default()
                },
                continuous: solve::ContinuousSolveSystem {
                    implicit_rhs: implicit,
                    implicit_row_targets: (vec![Some(solve::scalar_slot_y(0))]).into(),
                    ..Default::default()
                },
                initialization: solve::InitializationSolveSystem::construct(
                    solve::InitializationSystemInput {
                        row_roles: vec![solve::InitializationRowRole::Solved],
                        residual,
                        projection_plan: solve::InitializationProjectionPlan {
                            iterates_discretes: false,
                            blocks: vec![solve::InitializationProjectionBlock {
                                rows: vec![0],
                                unknowns: vec![solve::scalar_slot_y(0)],
                                scales: vec![solve::InitializationUnknownScale::Solver],
                            }],
                        },
                        ..Default::default()
                    },
                )
                .expect("initialization fixture has one checked owner per coordinate"),
                ..Default::default()
            },
            artifacts: solve::SolveArtifacts {
                discrete: Default::default(),
                continuous: solve::ContinuousSolveArtifacts {
                    implicit_jacobian_v: jacobian.clone(),
                    implicit_jacobian_v_scalar: to_scalar_program_block(&jacobian)
                        .expect("test Jacobian should scalarize"),
                    ..Default::default()
                },
                initialization: solve::InitializationSolveArtifacts {
                    residual_jacobian_v: jacobian,
                    ..Default::default()
                },
            },
            initial_y: vec![0.0].into(),
            parameters: vec![0.0].into(),
            ..Default::default()
        };
        let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
        let mut y = model.initial_y.to_vec();
        let mut p = model.parameters.to_vec();

        runtime
            .project_initial_variables(&mut y, &mut p, 0.0, 1.0e-10, 8)
            .expect("continuation should project the actual system");

        assert_eq!(p, vec![1.0]);
        assert!((y[0] - 1.0).abs() <= 1.0e-10);
    }

    #[test]
    fn settled_initialization_refreshes_delay_identity_from_the_projected_source() {
        let initial = block(vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::Const { dst: 1, value: 2.0 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ]]);
        let jacobian = block(vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let delay_time = scalar_block(vec![vec![
            solve::LinearOp::Const { dst: 0, value: 0.1 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let model = solve::SolveModel {
            problem: solve::SolveProblem {
                layout: crate::fixture_layout::named_y_layout(
                    rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                    vec!["source".to_string()],
                ),
                solve_layout: solve::SolveLayout {
                    state_scalar_count: 1,
                    compiled_parameter_len: 1,
                    ..Default::default()
                },
                initialization: solve::InitializationSolveSystem::construct(
                    solve::InitializationSystemInput {
                        row_roles: vec![solve::InitializationRowRole::Solved],
                        residual: initial,
                        projection_plan: solve::InitializationProjectionPlan {
                            iterates_discretes: false,
                            blocks: vec![solve::InitializationProjectionBlock {
                                rows: vec![0],
                                unknowns: vec![solve::scalar_slot_y(0)],
                                scales: vec![solve::InitializationUnknownScale::Solver],
                            }],
                        },
                        ..Default::default()
                    },
                )
                .expect("initialization fixture has one checked owner per coordinate"),
                events: solve::SolveEventPartition {
                    delays: solve::SolveDelayPartition {
                        source_rhs: scalar_block(vec![vec![
                            solve::LinearOp::LoadY { dst: 0, index: 0 },
                            solve::LinearOp::StoreOutput { src: 0 },
                        ]]),
                        delay_time_rhs: delay_time.clone(),
                        delay_max_rhs: delay_time,
                        value_parameter_indices: vec![0],
                        source_is_discrete: vec![false],
                    },
                    ..Default::default()
                },
                ..Default::default()
            },
            artifacts: solve::SolveArtifacts {
                discrete: Default::default(),
                initialization: solve::InitializationSolveArtifacts {
                    residual_jacobian_v: jacobian,
                    ..Default::default()
                },
                ..Default::default()
            },
            initial_y: vec![0.0].into(),
            parameters: vec![0.0].into(),
            ..Default::default()
        };
        let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
        let mut y = model.initial_y.to_vec();
        let mut p = model.parameters.to_vec();
        runtime
            .initialize_delay_history(0.0, &y, &mut p)
            .expect("delay history should seed from the declaration start");

        runtime
            .settle_initialization_system(&mut y, &mut p, 0.0, 1.0e-10, 8)
            .expect("initialization and delay identity should settle together");

        assert!((y[0] - 2.0).abs() <= 1.0e-10);
        assert!((p[0] - 2.0).abs() <= 1.0e-10);
    }

    /// The full implicit JVP over `[a | q, nested_q]` seeds and the update
    /// row's JVP, which carry a `q` direction through `nested_q` into `a`.
    fn fixed_algebraic_tangent_programs() -> (solve::ScalarProgramBlock, solve::ScalarProgramBlock)
    {
        let implicit_full_jacobian = block(vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::LoadSeed { dst: 1, index: 2 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ]]);
        let update_jacobian = block(vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 1 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let scalar = |block: &solve::ComputeBlock| {
            to_scalar_program_block(block).expect("fixture tangent programs scalarize")
        };
        (scalar(&implicit_full_jacobian), scalar(&update_jacobian))
    }

    /// Continuous row a = nested_q - 49.
    fn fixed_algebraic_implicit_residual() -> solve::ComputeBlock {
        block(vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::LoadP { dst: 1, index: 1 },
            solve::LinearOp::Const {
                dst: 2,
                value: 49.0,
            },
            solve::LinearOp::Binary {
                dst: 3,
                op: solve::BinaryOp::Sub,
                lhs: 1,
                rhs: 2,
            },
            solve::LinearOp::Binary {
                dst: 4,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 3,
            },
            solve::LinearOp::StoreOutput { src: 4 },
        ]])
    }

    fn fixed_algebraic_parameter_model() -> solve::SolveModel {
        // Continuous a = nested_q - 49; initialization update nested_q = q; initial
        // equation a = 0. The compiled partial JVP of the initial row w.r.t. q is
        // zero (it reads stored `a`); the settled total derivative is one.
        let implicit = fixed_algebraic_implicit_residual();
        let initial = block(vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let implicit_jacobian = block(vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        // The initial row's partial JVP is the same identity seed program.
        let partial_initial_jacobian = implicit_jacobian.clone();
        let (implicit_full_jacobian, update_jacobian) = fixed_algebraic_tangent_programs();
        let dependent_update = block(vec![vec![
            solve::LinearOp::LoadP { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]]);
        let mut model = solve::SolveModel {
            problem: solve::SolveProblem {
                layout: crate::fixture_layout::named_y_layout(
                    rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 2),
                    vec!["a".to_string()],
                ),
                solve_layout: solve::SolveLayout {
                    algebraic_scalar_count: 1,
                    compiled_parameter_len: 2,
                    ..Default::default()
                },
                continuous: solve::ContinuousSolveSystem {
                    implicit_rhs: implicit,
                    implicit_row_targets: (vec![Some(solve::scalar_slot_y(0))]).into(),
                    algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                        blocks: (vec![solve::AlgebraicProjectionBlock {
                            rows: vec![0],
                            y_indices: vec![0],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        }])
                        .into(),
                    },
                    ..Default::default()
                },
                initialization: solve::InitializationSolveSystem::construct(
                    solve::InitializationSystemInput {
                        residual: initial,
                        row_roles: vec![
                            solve::InitializationRowRole::SolvedThroughAlgebraicRefresh,
                        ],
                        projection_plan: solve::InitializationProjectionPlan {
                            iterates_discretes: false,
                            blocks: vec![solve::InitializationProjectionBlock {
                                rows: vec![0],
                                unknowns: vec![solve::scalar_slot_p(0)],
                                scales: vec![solve::InitializationUnknownScale::GuessMagnitude],
                            }],
                        },
                        update_rhs: to_scalar_program_block(&dependent_update)
                            .expect("dependent parameter update should scalarize"),
                        update_targets: vec![solve::scalar_slot_p(1)],
                        manifold_row_count: 0,
                        given_state_indices: Default::default(),
                    },
                )
                .expect("initialization fixture has one checked owner per coordinate"),
                ..Default::default()
            },
            artifacts: solve::SolveArtifacts {
                discrete: Default::default(),
                continuous: solve::ContinuousSolveArtifacts {
                    implicit_jacobian_v: implicit_jacobian.clone(),
                    implicit_jacobian_v_scalar: implicit_full_jacobian,
                    ..Default::default()
                },
                initialization: solve::InitializationSolveArtifacts {
                    residual_jacobian_v: partial_initial_jacobian,
                    update_jacobian_v: Some(update_jacobian),
                    ..Default::default()
                },
            },
            initial_y: vec![51.0].into(),
            parameters: vec![100.0, 100.0].into(),
            ..Default::default()
        };
        crate::test_fixtures::derive_structural_artifacts(&mut model);
        model
    }

    #[test]
    fn initial_updates_find_algebraic_reads_in_checked_nested_regions() {
        // MLS §8.6: initialization depends on the solved algebraic even when
        // its load is inside a checked nested region, rather than a top-level op.
        let row = vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let domain = rumoca_core::StructuredIndexDomain {
            binders: vec![rumoca_core::StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "iteration".into(),
                lower: 1,
                upper: 1,
                step: 1,
            }],
        };
        let fold = solve::FunctionFoldProgram::checked(domain, 1, 0, row.clone())
            .expect("checked single-iteration algebraic read");
        let conditional = solve::FunctionConditionalProgram::checked(
            0,
            vec![1],
            [(
                vec![
                    solve::LinearOp::Const { dst: 0, value: 1.0 },
                    solve::LinearOp::StoreOutput { src: 0 },
                ],
                row.clone(),
            )],
            row,
        )
        .expect("checked conditional algebraic read");
        for nested in [
            solve::LinearOp::FunctionFold {
                dst_start: 1,
                initial_start: 0,
                capture_start: 0,
                program: std::sync::Arc::new(fold),
            },
            solve::LinearOp::FunctionConditional {
                dst_start: 1,
                capture_start: 0,
                program: std::sync::Arc::new(conditional),
            },
        ] {
            let mut model = fixed_algebraic_parameter_model();
            let mut input = model.problem.initialization.clone().into_input();
            input.update_rhs = scalar_block(vec![vec![
                solve::LinearOp::Const { dst: 0, value: 0.0 },
                nested,
                solve::LinearOp::StoreOutput { src: 1 },
            ]]);
            model.problem.initialization = solve::InitializationSolveSystem::construct(input)
                .expect("checked nested initialization update");
            let mut outputs = [f64::NAN];
            solve_eval::eval_scalar_program_block_with_context(
                model.problem.initialization.update_rhs(),
                &model.initial_y,
                &model.parameters,
                0.0,
                Default::default(),
                &mut outputs,
            )
            .expect("canonical nested read executes");
            assert_eq!(outputs, [51.0], "reads the actual algebraic slot");
            assert!(
                updates_read_algebraic_slots(&model),
                "a nested LoadY still requires solved algebraic reconstruction"
            );
        }
        assert!(
            !updates_read_algebraic_slots(&fixed_algebraic_parameter_model()),
            "parameter-only update remains independent of algebraic refresh"
        );
    }

    #[test]
    fn fixed_algebraic_row_uses_total_sensitivity_of_continuous_refresh() {
        let model = fixed_algebraic_parameter_model();
        let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
        let mut y = model.initial_y.to_vec();
        let mut p = model.parameters.to_vec();

        runtime
            .settle_initialization_system(&mut y, &mut p, 0.0, 1.0e-9, 12)
            .expect("the settled algebraic equation should determine q");

        assert!((p[0] - 49.0).abs() <= 1.0e-7, "q={}", p[0]);
        assert!((p[1] - 49.0).abs() <= 1.0e-7, "nested_q={}", p[1]);
    }
}

/// A total-sensitivity seed spans `[solver-y | parameter]`.
fn check_total_seed_len(y: &[f64], p: &[f64], seed_len: usize) -> Result<(), RuntimeSolveError> {
    let expected = y.len().checked_add(p.len()).ok_or_else(|| {
        RuntimeSolveError::solve_ir(
            "initial total-sensitivity vector length exceeds host index range".to_string(),
        )
    })?;
    if seed_len != expected {
        return Err(RuntimeSolveError::solve_ir(format!(
            "initial total-sensitivity seed has {seed_len} values, expected {expected}"
        )));
    }
    Ok(())
}
