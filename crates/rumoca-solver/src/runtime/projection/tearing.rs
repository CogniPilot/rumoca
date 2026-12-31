//! Torn solve for one coupled algebraic projection block.
//!
//! When the constructor tore a coupled block into a small iteration (tear) set
//! plus an ordered back-substitution, the projection iterates Newton only over
//! the tear variables and recovers every other unknown by evaluating its causal
//! row's exact explicit assignment. This is the causalized solve OpenModelica
//! performs: it keeps the nonlinear system at the tear dimension and never
//! forms the dense, often ill-conditioned Jacobian over the whole loop, so the
//! block converges from starts where the dense block Newton diverges.
//!
//! Back-substitution is exact-only by construction. Every causal step is an
//! exact explicit assignment for its unknown: prepare-time tearing
//! normalization promotes any step that is not exact into the reduced Newton
//! (its unknown becomes a tear variable and its row a reduced residual), so all
//! nonlinearity and multi-root robustness is carried by the reduced Newton.s
//! tangent-plan Jacobian and line search rather than a fragile isolated 1D
//! solve. A causal step therefore never runs an inner iteration; it evaluates
//! the certified target isolator once. The runtime still fails closed: if the
//! exactness invariant is ever violated it declines the step rather than
//! accepting an under-solved value.
//!
//! Every evaluation of the block goes through one sweep primitive
//! ([`ImplicitProjectionModel::torn_block_sweep`]): back-substitution followed
//! by the reduced residual rows. Models that can batch the sweep into a single
//! call override it; the per-row default here is the reference semantics.
//!
//! A torn solve can settle the block, pass a reduced solution requiring
//! full-coordinate refinement to the block Newton solve, or decline and
//! restore the incoming point.

use rumoca_eval_solve::TornTangentMut;
use rumoca_eval_solve::linalg::{DenseMatrix, residual_entry};
use rumoca_ir_solve as solve;

use super::block_step::{TrialMotion, halve, propose_from_saved, trial_coordinate};
use super::converged_correction::ConvergedCorrection;
use super::scaling::{
    ScaledNewtonSystem, jacobian_row_scales_into, model_variable_scale, scaled_residual_converged,
    scaled_residual_norm,
};
use super::{
    ImplicitProjectionModel, KernelAnswer, KernelRequest, ProjectionBlockUpdate, RuntimeSolveError,
    TornBlock, write_selected_jacobian_rows,
};
use crate::numerics::scaling as kernels;

use rumoca_eval_solve::projection_policy::{
    TORN_BACKTRACK_STEPS, TORN_OUTER_MAX_ITERS, TORN_SUFFICIENT_DECREASE,
};

/// Attempt the torn solve of one coupled block.
///
/// An unsettled update is a reduced solution that still needs full Newton
/// refinement. A decline (`None`) restores every incoming value.
pub(super) fn project_torn_algebraic_block<M: ImplicitProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    block: TornBlock<'_>,
    tol: f64,
    certify_coordinates: bool,
) -> Result<Option<ProjectionBlockUpdate>, RuntimeSolveError> {
    let tearing = block.tearing;
    if tearing.tear_y_indices.len() != tearing.residual_rows.len() {
        return Ok(None);
    }
    // Decline any plan whose tear or causal unknowns fall outside solver storage
    // rather than index out of bounds; the caller then solves the block densely.
    let out_of_range = tearing
        .tear_y_indices
        .iter()
        .chain(tearing.causal_steps.iter().map(|step| &step.y_index))
        .any(|&index| index >= y.len());
    if out_of_range {
        return Ok(None);
    }
    let Some(cache) = model.algebraic_newton_cache(block.index) else {
        return project_with_workspace(
            model,
            (y, p, t),
            block,
            tol,
            certify_coordinates,
            &mut TornWorkspace::default(),
        );
    };
    let mut work = cache.borrow_mut().torn_workspace.take().unwrap_or_default();
    let result =
        project_with_workspace(model, (y, p, t), block, tol, certify_coordinates, &mut work);
    cache.borrow_mut().torn_workspace = Some(work);
    result
}

/// Storage only. Each attempt saves a fresh snapshot and starts without
/// a previous step, so no numerical result survives from an earlier call.
#[derive(Clone, Default)]
pub(super) struct TornWorkspace {
    snapshot: TornValues,
    tangent: TangentStorage,
    current: SweepPoint,
    trial: SweepPoint,
    variable_scales: Vec<f64>,
    row_scales: Vec<f64>,
    delta: Vec<f64>,
    chord_delta: Vec<f64>,
}

/// An accepted residual must travel with the values used to produce it.
#[derive(Clone, Default)]
struct SweepPoint {
    base: TornValues,
    residual: Vec<f64>,
}

fn project_with_workspace<M: ImplicitProjectionModel>(
    model: &M,
    (y, p, t): (&mut [f64], &[f64], f64),
    block: TornBlock<'_>,
    tol: f64,
    certify_coordinates: bool,
    work: &mut TornWorkspace,
) -> Result<Option<ProjectionBlockUpdate>, RuntimeSolveError> {
    let tearing = block.tearing;
    let snapshot = &mut work.snapshot;
    snapshot.capture(tearing, y);
    let residual = &mut work.current.residual;
    residual.clear();
    residual.reserve_exact(tearing.residual_rows.len());
    // A failed sweep or Newton step leaves `y` as the torn attempt found it.
    let swept = model.torn_block_sweep(tearing, y, p, t, residual);
    if !swept.inspect_err(|_| snapshot.restore(tearing, y))? {
        snapshot.restore(tearing, y);
        return Ok(None);
    }

    // The sweep writes only causal unknowns and the scales read only tear
    // slots, so computing them after the residual rows leaves the values the
    // pre-sweep ordering produced.
    work.variable_scales.clear();
    work.variable_scales.extend(
        tearing
            .tear_y_indices
            .iter()
            .map(|&index| model_variable_scale(model, index, y[index])),
    );

    if !all_finite(residual) {
        snapshot.restore(tearing, y);
        return Ok(None);
    }

    let mut previous = None;
    for _ in 0..TORN_OUTER_MAX_ITERS {
        // A converged correction marks no change (`converged_correction`), so
        // the block changed only if it had moved before the step that applies it.
        let moved = work.snapshot.changed(tearing, y);
        // After an exact Newton step, the step's own row scales license the
        // residual check at the new point: it settles an uncertified refresh
        // without forming the Jacobian again. Certification still checks the
        // recovered coordinates' corrections, which a residual that meets
        // tolerance through an ill-conditioned recovery does not bound.
        if !certify_coordinates
            && matches!(previous, Some(SweepSource::Newton))
            && scaled_residual_converged(&work.current.residual, &work.row_scales, tol)
        {
            return Ok(Some(ProjectionBlockUpdate {
                changed: moved,
                settled: true,
            }));
        }
        let step = advance_torn_newton(
            model,
            (y, p, t),
            block,
            tol,
            certify_coordinates,
            previous,
            work,
        );
        match step.inspect_err(|_| work.snapshot.restore(tearing, y))? {
            TornStep::Settled | TornStep::Corrected => {
                return Ok(Some(ProjectionBlockUpdate {
                    changed: moved,
                    settled: true,
                }));
            }
            TornStep::Advanced(kind) => {
                std::mem::swap(&mut work.current, &mut work.trial);
                previous = Some(kind);
            }
            TornStep::Refine => {
                return Ok(Some(ProjectionBlockUpdate {
                    changed: moved,
                    settled: false,
                }));
            }
            TornStep::Decline => {
                work.snapshot.restore(tearing, y);
                return Ok(None);
            }
        }
    }

    // The reduced Newton exhausted its iterations without meeting tolerance.
    // Restore the incoming values so the dense fallback starts exactly where it
    // would have without the torn attempt.
    work.snapshot.restore(tearing, y);
    Ok(None)
}

enum SweepSource {
    Newton,
    SingularSeed,
}

/// Outcome of one reduced Newton iteration over the tear variables.
enum TornStep {
    /// The reduced residual meets tolerance; the block is solved.
    Settled,
    /// Under certification, the reduced residual and every correction meet
    /// tolerance; `y` holds the point of the undamped correction, applied as a
    /// dense block applies its converged correction (`converged_correction`).
    Corrected,
    /// A new trial point and its pre-sweep causal values. Only an exact
    /// Newton step supplies row scales for the next convergence check.
    Advanced(SweepSource),
    /// The reduced point still needs a correction in the original coordinates.
    Refine,
    /// The torn solve cannot proceed; the caller falls back to the dense solve.
    Decline,
}

/// Advance the reduced Newton by one iteration from the current point in `y`.
///
/// On `Advanced` `y` holds the accepted point; on `Settled` it holds the
/// converged point; on `Corrected` the converged point moved by its
/// correction; on `Decline` it is restored to the point held on entry.
fn advance_torn_newton<M: ImplicitProjectionModel>(
    model: &M,
    (y, p, t): (&mut [f64], &[f64], f64),
    block: TornBlock<'_>,
    tol: f64,
    certify_coordinates: bool,
    previous: Option<SweepSource>,
    work: &mut TornWorkspace,
) -> Result<TornStep, RuntimeSolveError> {
    let tearing = block.tearing;
    let residual = &work.current.residual;
    let variable_scales = &work.variable_scales;
    // A residual that is exactly zero rowwise satisfies every positive scaled
    // tolerance (`scaled_tolerance` never falls below `f64::MIN_POSITIVE`),
    // so the fresh tangent Jacobian's row scales could only confirm
    // what is already proven; settle without paying the Jacobian sweeps. This
    // mirrors the dense block's exact-zero shortcut and, like it, settles
    // without probing the Jacobian at the solved point. It stays out of
    // coordinate certification, which also requires the Newton correction to
    // be within tolerance and therefore needs the Jacobian. A nonzero
    // residual keeps the full path: its convergence test reads the fresh row
    // scales, which can shrink between iterates, so passing under stale
    // scales proves nothing.
    if !certify_coordinates && residual.iter().all(|value| *value == 0.0) {
        return Ok(TornStep::Settled);
    }
    let SweepPoint {
        base,
        residual: trial,
    } = &mut work.trial;
    base.capture(tearing, y);
    let Some(jacobian) = work
        .tangent
        .evaluate(model, (&*y, p, t), block, certify_coordinates)?
    else {
        return Ok(TornStep::Decline);
    };
    let row_scales = &mut work.row_scales;
    jacobian_row_scales_into(
        jacobian.residual,
        variable_scales,
        variable_scales,
        None,
        row_scales,
    );
    let converged = scaled_residual_converged(residual, row_scales, tol);
    if jacobian.vanished {
        if converged {
            return Ok(TornStep::Decline);
        }
        return sweep_singular_seed(model, (y, p, t), tearing, &jacobian, variable_scales, trial);
    }
    let system = ScaledNewtonSystem {
        revision: None,
        jacobian: jacobian.residual,
        residual,
        row_scales,
        variable_scales,
        structure: None,
        tolerance: tol,
    };
    let delta = &mut work.delta;
    if model
        .solve_algebraic_newton_delta(block.index, system, delta)
        .is_none()
        || !all_finite(delta)
    {
        return Ok(TornStep::Decline);
    }
    let mut step = LineSearchStep {
        trial,
        chord: (certify_coordinates && !converged && delta.len() > 1)
            .then_some((block.index, system)),
        chord_delta: &mut work.chord_delta,
        base,
        delta: delta.as_slice(),
        row_scales,
        before: scaled_residual_norm(residual, row_scales),
        tol,
        alpha: 1.0,
    };
    // Small tear corrections can still produce large recovered-coordinate
    // changes. Certification checks the undamped step through the complete
    // causal sweep as well as the tear coordinates.
    // A significant converged correction is applied (`converged_correction`).
    if converged && jacobian.recovered.is_none() {
        return Ok(TornStep::Settled);
    }
    if converged
        && let Some(recovered) = jacobian.recovered
        && let Some(correction) = ConvergedCorrection::check(delta, variable_scales, tol)
    {
        let keep = correction.significant();
        if recovered_correction_converged(model, base, tearing, recovered, delta.as_slice(), tol)
            && causal_correction_converged(
                model,
                y,
                (p, t),
                tearing,
                &mut step,
                if previous.is_some() {
                    &work.current.base
                } else {
                    &work.snapshot
                },
                keep,
            )?
        {
            return Ok(if keep {
                TornStep::Corrected
            } else {
                TornStep::Settled
            });
        }
        // Reconstructing a sensitive coordinate from a tear displaced by
        // a few ulps can alternate between inaccurate values indefinitely.
        // Correct the complete block at this point instead of repeating the
        // same back-substitution or discarding the Newton progress.
        if matches!(previous, Some(SweepSource::Newton)) && !keep && !step.stalled() {
            return Ok(TornStep::Refine);
        }
    }
    line_search(model, y, p, t, tearing, step)
}

/// A zero slope can appear only after eliminating causal copies. Sweep
/// the displaced seed and require fresh scales before checking convergence.
fn sweep_singular_seed(
    model: &dyn ImplicitProjectionModel,
    (y, p, t): (&mut [f64], &[f64], f64),
    tearing: &solve::BlockTearing,
    jacobian: &ReducedJacobian<'_>,
    variable_scales: &[f64],
    trial: &mut Vec<f64>,
) -> Result<TornStep, RuntimeSolveError> {
    if !super::nudge_singular_zero_seed(
        y,
        &tearing.tear_y_indices,
        &jacobian.residual.as_dense(),
        variable_scales,
    ) {
        return Ok(TornStep::Decline);
    }
    if sweep_trial(model, (y, p, t), tearing, trial)? {
        return Ok(TornStep::Advanced(SweepSource::SingularSeed));
    }
    Ok(TornStep::Decline)
}

/// Each trial starts with an empty output, even after a declined or
/// non-finite sweep that wrote only part of its result.
fn sweep_trial<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    (y, p, t): (&mut [f64], &[f64], f64),
    tearing: &solve::BlockTearing,
    trial: &mut Vec<f64>,
) -> Result<bool, RuntimeSolveError> {
    trial.clear();
    trial.reserve_exact(tearing.residual_rows.len());
    Ok(model.torn_block_sweep(tearing, y, p, t, trial)? && all_finite(trial))
}

/// Per-row torn sweep: back-substitute every causal step in order, then
/// evaluate the reduced residual rows into `residual_out` (NaN for a row that
/// yields no finite scalar value). Returns `false` when any causal step
/// cannot be evaluated to a finite value, in which case the caller declines
/// the torn solve, restores `y`, and falls back to the dense block Newton.
///
/// This is both the default [`ImplicitProjectionModel::torn_block_sweep`] and
/// the reference semantics a batching override must reproduce bit for bit.
pub(crate) fn per_row_torn_block_sweep<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    tearing: &solve::BlockTearing,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    residual_out: &mut Vec<f64>,
) -> Result<bool, RuntimeSolveError> {
    for step in &tearing.causal_steps {
        if !solve_causal_step(model, y, p, t, step.row, step.y_index)? {
            return Ok(false);
        }
    }
    residual_out.clear();
    for &row in &tearing.residual_rows {
        residual_out.push(residual_row(model, y, p, t, row)?.unwrap_or(f64::NAN));
    }
    Ok(true)
}

/// Recover one causal unknown by evaluating its exact explicit assignment.
///
/// Prepare-time tearing normalization guarantees every causal step is an exact
/// explicit assignment for its unknown, so this only ever evaluates the
/// certified target isolator once; there is no inner iteration to under-solve.
/// The step still fails closed: if the exactness invariant is ever violated, or
/// the isolator yields no finite value, it declines (`Ok(false)`) so the caller
/// falls back to the dense block Newton rather than accepting a wrong value.
fn solve_causal_step<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    row: usize,
    y_index: usize,
) -> Result<bool, RuntimeSolveError> {
    if y_index >= y.len() {
        return Ok(false);
    }
    let exact = model.implicit_target_assignment_is_exact(row, y_index);
    debug_assert!(
        exact,
        "causal back-substitution requires an exact explicit assignment; \
         a non-exact step must be promoted to a tear variable at prepare time"
    );
    if !exact {
        return Ok(false);
    }
    match model.isolation_value(row, y_index, y, p, t)? {
        Some(value) => {
            y[y_index] = value;
            Ok(true)
        }
        None => Ok(false),
    }
}

fn all_finite(values: &[f64]) -> bool {
    values.iter().all(|value| value.is_finite())
}

/// A sweep may ask for residuals alone, then certify coordinates on a
/// later sweep. Keep both allocations, but expose only this sweep's writes.
#[derive(Clone, Default)]
struct TangentStorage {
    residual: Option<super::BlockJacobian>,
    recovered: Option<DenseMatrix>,
}

struct ReducedJacobian<'a> {
    vanished: bool,
    residual: &'a super::BlockJacobian,
    recovered: Option<&'a DenseMatrix>,
}

impl TangentStorage {
    /// Form the reduced Jacobian at the swept point. A missing plan takes
    /// the row JVPs. A singular causal step declines the torn solve.
    fn evaluate(
        &mut self,
        model: &impl ImplicitProjectionModel,
        point: (&[f64], &[f64], f64),
        block: TornBlock<'_>,
        certify_coordinates: bool,
    ) -> Result<Option<ReducedJacobian<'_>>, RuntimeSolveError> {
        let tearing = block.tearing;
        let tears = tearing.tear_y_indices.len();
        let steps = tearing.causal_steps.len();
        let kept = self.residual.take();
        let kept = kept.filter(|m| m.shape() == (tears, tears));
        let residual = self
            .residual
            .insert(kept.unwrap_or_else(|| super::BlockJacobian::zeros(tears, tears)));
        let mut recovered = certify_coordinates.then(|| {
            let kept = self.recovered.take();
            let kept = kept.filter(|m| m.shape() == (steps, tears));
            self.recovered
                .insert(kept.unwrap_or_else(|| DenseMatrix::zeros(steps, tears)))
        });
        let mut output = TornTangentMut {
            residual: residual.storage_mut(),
            recovered: recovered.as_deref_mut().map(DenseMatrix::as_mut_slice),
        };
        match model.linked_kernel(KernelRequest::TornJacobian {
            block,
            point,
            output: TornTangentMut {
                residual: output.residual,
                recovered: output.recovered.as_deref_mut(),
            },
        })? {
            KernelAnswer::TornJacobian => {}
            KernelAnswer::TornJacobianSingular => return Ok(None),
            _ => {
                if model_torn_tangent(model, point, tearing, output)?.is_none() {
                    return Ok(None);
                }
            }
        }
        let recovered = recovered.map(|matrix| &*matrix);
        if !all_finite(residual.stored_values())
            || recovered.is_some_and(|m| !all_finite(m.as_slice()))
        {
            return Ok(None);
        }
        let matrix = residual.as_dense();
        let vanished = (0..tears).any(|r| matrix.row(r).all(|entry| entry == 0.0))
            || (0..tears).any(|c| matrix.column(c).iter().all(|&entry| entry == 0.0));
        Ok(Some(ReducedJacobian {
            residual,
            recovered,
            vanished,
        }))
    }
}

/// The torn tangent of a model without a tangent plan, one direction at a time
/// (`TornTangentEvaluator`'s one-direction form): every causal step's
/// coefficient with its target seeded alone, then each tear column through the
/// steps in sweep order and the reduced rows. `None` when a coefficient is
/// not finite.
fn model_torn_tangent(
    model: &dyn ImplicitProjectionModel,
    (y, p, t): (&[f64], &[f64], f64),
    tearing: &solve::BlockTearing,
    mut output: TornTangentMut<'_>,
) -> Result<Option<()>, RuntimeSolveError> {
    let tears = tearing.tear_y_indices.len();
    let steps = &tearing.causal_steps;
    let mut seed = vec![0.0; y.len()];
    let tangent = |seed: &[f64], row: usize| -> Result<f64, RuntimeSolveError> {
        let mut value = [0.0];
        write_selected_jacobian_rows(
            model,
            (y, p, t),
            seed,
            &[row],
            "torn block tangent",
            &mut value,
        )?;
        Ok(value[0])
    };
    let mut coefficients = Vec::with_capacity(steps.len());
    for step in steps {
        seed[step.y_index] = 1.0;
        let coefficient = tangent(&seed, step.row)?;
        seed[step.y_index] = 0.0;
        if !rumoca_eval_solve::causal_coefficient_is_finite(coefficient) {
            return Ok(None);
        }
        coefficients.push(coefficient);
    }
    for (column, &tear) in tearing.tear_y_indices.iter().enumerate() {
        seed[tear] = 1.0;
        for (index, (step, coefficient)) in steps.iter().zip(&coefficients).enumerate() {
            let value = residual_entry(tangent(&seed, step.row)?, *coefficient);
            seed[step.y_index] = value;
            if let Some(recovered) = &mut output.recovered {
                recovered[column * steps.len() + index] = value;
            }
        }
        for (row, &residual_row) in tearing.residual_rows.iter().enumerate() {
            output.residual[column * tears + row] = tangent(&seed, residual_row)?;
        }
        seed[tear] = 0.0;
        for step in steps {
            seed[step.y_index] = 0.0;
        }
    }
    Ok(Some(()))
}

/// Backtracking line search along the reduced Newton direction. Accepts the
/// first trial that reaches tolerance or demonstrates sufficient decrease.
/// Each halving is counted at the projection site.
fn line_search<M: ImplicitProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    tearing: &solve::BlockTearing,
    mut step: LineSearchStep<'_>,
) -> Result<TornStep, RuntimeSolveError> {
    for _ in 0..TORN_BACKTRACK_STEPS {
        // Halving cannot recover progress once every tear update rounds away.
        if step.stalled() {
            break;
        }
        if line_search_step(model, y, p, t, tearing, &mut step)? {
            return Ok(TornStep::Advanced(SweepSource::Newton));
        }
        step.alpha = halve(step.alpha);
        crate::runtime::fallbacks::note_torn_step_halving();
    }
    step.base.restore(tearing, y);
    Ok(TornStep::Decline)
}

/// One backtracking candidate: the base point, Newton direction, acceptance
/// scales, and the step fraction under trial.
struct LineSearchStep<'a> {
    trial: &'a mut Vec<f64>,
    chord: Option<(usize, ScaledNewtonSystem<'a>)>,
    chord_delta: &'a mut Vec<f64>,
    base: &'a TornValues,
    delta: &'a [f64],
    row_scales: &'a [f64],
    before: f64,
    tol: f64,
    alpha: f64,
}

impl LineSearchStep<'_> {
    /// Install the whole tear step from its saved origin or none of it.
    fn apply_tears(
        &self,
        tearing: &solve::BlockTearing,
        y: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let origin = &self.base.values[..self.base.tears];
        let motion =
            propose_from_saved(y, &tearing.tear_y_indices, origin, self.alpha, self.delta)?;
        Ok(!matches!(motion, TrialMotion::NonFinite { .. }))
    }

    fn stalled(&self) -> bool {
        self.delta.iter().enumerate().all(|(tear, &delta)| {
            let current = self.base.tear(tear);
            let (_, _, changed) = trial_coordinate(current, self.alpha, delta);
            !changed
        })
    }

    fn sufficient_decrease(&self, before: f64, after: f64) -> bool {
        kernels::array_sufficient_decrease(before, after, self.alpha, TORN_SUFFICIENT_DECREASE)
    }

    /// Compare both residuals in the same coordinates, using the Jacobian
    /// and scales at the base point. This test only advances the iteration.
    /// The next point still needs its own Jacobian and recovery checks.
    fn chord_decreased(&mut self, model: &impl ImplicitProjectionModel) -> bool {
        let Some((block, system)) = self.chord.filter(|_| self.alpha == 1.0) else {
            return false;
        };
        let Some(()) = model.solve_algebraic_newton_delta(
            block,
            ScaledNewtonSystem {
                residual: self.trial,
                ..system
            },
            self.chord_delta,
        ) else {
            return false;
        };
        self.sufficient_decrease(
            scaled_residual_norm(self.delta, system.variable_scales),
            scaled_residual_norm(self.chord_delta, system.variable_scales),
        )
    }
}

fn recovered_correction_converged<M: ImplicitProjectionModel>(
    model: &M,
    base: &TornValues,
    tearing: &solve::BlockTearing,
    jacobian: &DenseMatrix,
    delta: &[f64],
    tol: f64,
) -> bool {
    jacobian.nrows() == tearing.causal_steps.len()
        && jacobian.row_products_satisfy(delta, |row, correction| {
            let nominal = model.variable_scale_for_y_index(tearing.causal_steps[row].y_index);
            kernels::array_accepts_correction(correction, nominal, base.causal(row), tol)
        })
}

/// Whether the undamped step moves every causal target within tolerance. The
/// trial runs in `y`, which holds the step's base on entry; it keeps the
/// step's point when the step converges and `keep` asks for it, and holds the
/// base otherwise.
fn causal_correction_converged<M: ImplicitProjectionModel>(
    model: &M,
    y: &mut [f64],
    (p, t): (&[f64], f64),
    tearing: &solve::BlockTearing,
    step: &mut LineSearchStep<'_>,
    previous_sweep_base: &TornValues,
    keep: bool,
) -> Result<bool, RuntimeSolveError> {
    if tearing.causal_steps.is_empty() {
        return Ok(!keep || step.apply_tears(tearing, y)?);
    }
    // The preceding sweep already evaluated this finite, converged residual.
    // Only tear and causal coordinates can differ between these two trials.
    // Compare the actual rounded candidate, including the sign of zero; `y`
    // then already holds the step's point.
    if step.before.is_finite() && previous_sweep_base.matches_candidate(step) {
        return Ok(true);
    }
    let accepted = line_search_step(model, y, p, t, tearing, step)?;
    let converged = accepted
        && tearing
            .causal_steps
            .iter()
            .enumerate()
            .all(|(row, causal)| {
                let base = step.base.causal(row);
                let nominal = model.variable_scale_for_y_index(causal.y_index);
                kernels::array_agrees_with_origin(y[causal.y_index], nominal, base, step.tol)
            });
    if !(converged && keep) {
        step.base.restore(tearing, y);
    }
    Ok(converged)
}

/// Evaluate one backtracking candidate into the step's trial buffer.
/// `y` holds the candidate point on acceptance and stays at the (partially
/// written) trial point otherwise; the caller resets it from `base` before
/// the next trial or on exhaustion.
fn line_search_step<M: ImplicitProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    tearing: &solve::BlockTearing,
    step: &mut LineSearchStep<'_>,
) -> Result<bool, RuntimeSolveError> {
    step.base.restore_causal(tearing, y);
    if !step.apply_tears(tearing, y)? || !sweep_trial(model, (y, p, t), tearing, step.trial)? {
        return Ok(false);
    }
    let norm = scaled_residual_norm(step.trial, step.row_scales);
    Ok(norm.is_finite()
        && (scaled_residual_converged(step.trial, step.row_scales, step.tol)
            || step.sufficient_decrease(step.before, norm)
            || step.chord_decreased(model)))
}

fn residual_row<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    y: &[f64],
    p: &[f64],
    t: f64,
    row: usize,
) -> Result<Option<f64>, RuntimeSolveError> {
    Ok(model
        .eval_implicit_residual_row(row, y, p, t)?
        .filter(|value| value.is_finite()))
}

/// The coordinates a torn solve writes, as they were when saved: its tear
/// coordinates, then its causal targets. The sweep writes only causal targets
/// and the reduced Newton only tears, so restoring these restores `y`.
#[derive(Clone, Default)]
struct TornValues {
    values: Vec<f64>,
    tears: usize,
}

impl TornValues {
    fn capture(&mut self, tearing: &solve::BlockTearing, y: &[f64]) {
        self.tears = tearing.tear_y_indices.len();
        self.values.clear();
        self.values
            .reserve_exact(self.tears + tearing.causal_steps.len());
        self.values
            .extend(tearing.tear_y_indices.iter().map(|&index| y[index]));
        self.values
            .extend(tearing.causal_steps.iter().map(|step| y[step.y_index]));
    }

    fn tear(&self, tear: usize) -> f64 {
        self.values[tear]
    }

    fn causal(&self, step: usize) -> f64 {
        self.values[self.tears + step]
    }

    fn matches_candidate(&self, step: &LineSearchStep<'_>) -> bool {
        step.delta.iter().enumerate().all(|(index, &delta)| {
            let current = step.base.tear(index);
            let (candidate, valid, _) = trial_coordinate(current, step.alpha, delta);
            valid && candidate.to_bits() == current.to_bits()
        }) && self.values[self.tears..]
            .iter()
            .zip(&step.base.values[step.base.tears..])
            .all(|(before, now)| before.to_bits() == now.to_bits())
    }

    fn restore(&self, tearing: &solve::BlockTearing, y: &mut [f64]) {
        for (&index, &value) in tearing.tear_y_indices.iter().zip(&self.values) {
            y[index] = value;
        }
        self.restore_causal(tearing, y);
    }

    fn restore_causal(&self, tearing: &solve::BlockTearing, y: &mut [f64]) {
        for (step, &value) in tearing.causal_steps.iter().zip(&self.values[self.tears..]) {
            y[step.y_index] = value;
        }
    }

    /// Whether the solve moved a coordinate it writes.
    fn changed(&self, tearing: &solve::BlockTearing, y: &[f64]) -> bool {
        let tears = tearing.tear_y_indices.iter().copied();
        let causal = tearing.causal_steps.iter().map(|step| step.y_index);
        tears
            .chain(causal)
            .zip(&self.values)
            .any(|(index, &value)| y[index] != value)
    }
}
