//! Row scaling and the scaled Newton system for the algebraic projection.
//!
//! Scaling rows by their own magnitude before measuring convergence, so that a
//! residual test is a statement about the unknowns rather than about the units
//! the equations happen to be written in, is J. E. Dennis Jr. and R. B.
//! Schnabel, "Numerical Methods for Unconstrained Optimization and Nonlinear
//! Equations", SIAM 1996, section 7.2 and the scaled stopping criteria of
//! section 7.2.1.

#[cfg(test)]
mod origin_bounded_tests;

use crate::numerics::scaling as kernels;
use rumoca_eval_solve::linalg::DenseMatrix;
use rumoca_eval_solve::tensor_policy::{LinearSolveKernel, select_linear_solve_kernel};
use rumoca_ir_solve as solve;

use super::{
    AlgebraicProjectionModel, BlockJacobian, ImplicitProjectionModel, RuntimeSolveError,
    SparseNewtonCache, algebraic_block_jacobian, initial_block_jacobian, y_index_for_slot,
};

pub(super) fn scaled_residual_converged(values: &[f64], scales: &[f64], tol: f64) -> bool {
    converged_above_floor(values, scales, tol, 1.0).is_some()
}

/// Only a converged vector has a decision about applying its correction.
pub(super) fn converged_above_floor(
    values: &[f64],
    scales: &[f64],
    tol: f64,
    floor_fraction: f64,
) -> Option<bool> {
    let (accepted, significant) =
        kernels::array_assess(values.len(), values, scales, tol, floor_fraction)?;
    accepted.then_some(significant)
}

pub(in crate::runtime) fn scaled_residual_norm(residual: &[f64], scales: &[f64]) -> f64 {
    match kernels::array_residual_norm(residual.len(), residual, scales) {
        Some((norm, true)) => norm,
        _ => f64::INFINITY,
    }
}

pub(in crate::runtime) fn valid_variable_scale(scale: f64) -> f64 {
    kernels::array_effective(scale)
}

pub(super) fn scaled_coefficient(value: f64, column_scale: f64, row_scale: f64) -> f64 {
    kernels::array_condition(value, column_scale, row_scale)
}

pub(super) fn model_variable_scale<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    index: usize,
    current_value: f64,
) -> f64 {
    declared_variable_scale(model.variable_scale_for_y_index(index), current_value)
}

/// The solver-Y coordinate whose scale is each row's fallback: its implicit
/// target, if it has one in solver Y.
pub(super) fn fallback_targets<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    owner: Option<&solve::ProjectionBlocks>,
    block: &solve::AlgebraicProjectionBlock,
) -> Vec<Option<usize>> {
    let mut targets = Vec::new();
    write_fallback_targets(model, owner, block, &mut targets);
    targets
}

fn write_fallback_targets<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    owner: Option<&solve::ProjectionBlocks>,
    block: &solve::AlgebraicProjectionBlock,
    targets: &mut Vec<Option<usize>>,
) {
    targets.clear();
    if let Some(bound) = owner
        .zip(model.implicit_row_targets())
        .and_then(|(owner, targets)| owner.bound_row_targets(block, targets))
    {
        debug_assert_eq!(bound.len(), block.rows.len());
        targets.extend(bound.iter().map(|slot| slot.and_then(y_index_for_slot)));
    } else {
        targets.extend(
            block
                .rows
                .iter()
                .map(|&row| model.implicit_target(row).and_then(y_index_for_slot)),
        );
    }
}

/// Temporary scales for nonlinear blocks. Only the storage survives a new point.
#[derive(Default)]
pub(super) struct BlockScales {
    targets: Vec<Option<usize>>,
    measures: BlockMeasures,
}

impl BlockScales {
    pub(super) fn evaluate<M: ImplicitProjectionModel + ?Sized>(
        &mut self,
        model: &M,
        y: &[f64],
        (block, owner): (
            &solve::AlgebraicProjectionBlock,
            Option<&solve::ProjectionBlocks>,
        ),
        jacobian: &BlockJacobian,
        structure: Option<&solve::StructuralPattern>,
    ) -> (&[f64], &[f64]) {
        write_fallback_targets(model, owner, block, &mut self.targets);
        self.measures
            .reset(model, y, (block, &self.targets), jacobian, structure);
        (&self.measures.row_scales, &self.measures.variable_scales)
    }
}

/// A block's scales at one point with what its origin-bounded certificate
/// reads of the same Jacobian, each row measured once.
#[derive(Clone, Default)]
pub(super) struct BlockMeasures {
    /// Each row's scale: its largest contribution, or its fallback's scale.
    pub(super) row_scales: Vec<f64>,
    pub(super) variable_scales: Vec<f64>,
    /// Largest finite magnitude of each row over its structural entries
    /// (every column without a pattern).
    pub(super) row_magnitudes: Vec<f64>,
    /// Whether each row's scale comes from a nonzero finite contribution
    /// rather than its fallback.
    row_derived: Vec<bool>,
    /// Number of rows whose scale must still be read from a coordinate.
    fallback_count: usize,
}

impl BlockMeasures {
    fn reset<M: ImplicitProjectionModel + ?Sized>(
        &mut self,
        model: &M,
        y: &[f64],
        (block, targets): (&solve::AlgebraicProjectionBlock, &[Option<usize>]),
        jacobian: &BlockJacobian,
        structure: Option<&solve::StructuralPattern>,
    ) {
        self.variable_scales.clear();
        self.variable_scales.extend(
            block
                .y_indices
                .iter()
                .map(|&index| model_variable_scale(model, index, y[index])),
        );
        let rows = jacobian.nrows();
        self.row_scales.resize(rows, 0.0);
        self.row_magnitudes.resize(rows, 0.0);
        self.row_derived.clear();
        self.row_derived.resize(rows, false);
        self.fallback_count = rows;
        self.remeasure(model, y, targets, jacobian, structure, 0..rows);
    }

    pub(super) fn all_derived(&self) -> bool {
        debug_assert_eq!(
            self.fallback_count,
            self.row_derived.iter().filter(|&&derived| !derived).count()
        );
        self.fallback_count == 0
    }

    #[cfg(debug_assertions)]
    pub(super) fn derivations(&self) -> &[bool] {
        &self.row_derived
    }

    /// Measure the indicated Jacobian rows under the held variable scales.
    /// A fallback can read a coordinate outside the block, so it must be
    /// refreshed even if the entire Jacobian is unchanged. The return value
    /// records whether the scaled system needs a new revision.
    pub(super) fn remeasure<M: ImplicitProjectionModel + ?Sized>(
        &mut self,
        model: &M,
        y: &[f64],
        targets: &[Option<usize>],
        jacobian: &BlockJacobian,
        structure: Option<&solve::StructuralPattern>,
        rows: impl Iterator<Item = usize>,
    ) -> bool {
        let mut changed = false;
        for row in rows {
            let measure = RowMeasure::of(jacobian, row, &self.variable_scales, structure);
            self.row_scales[row] = measure.contribution;
            self.row_magnitudes[row] = measure.magnitude;
            let old = std::mem::replace(&mut self.row_derived[row], measure.derived());
            self.fallback_count -= usize::from(!old);
            self.fallback_count += usize::from(!measure.derived());
            changed = true;
        }
        if self.all_derived() {
            return changed;
        }
        for (row, &derived) in self.row_derived.iter().enumerate() {
            if derived {
                continue;
            }
            let fallback = match targets.get(row) {
                Some(Some(index)) => model_variable_scale(model, *index, y[*index]),
                Some(None) => self.variable_scales.get(row).copied().unwrap_or(1.0),
                None => 1.0,
            };
            changed |= self.row_scales[row].to_bits() != fallback.to_bits();
            self.row_scales[row] = fallback;
        }
        changed
    }
}

/// [`BlockMeasures`] of `block` at `y`, where `targets` are its rows'
/// [`fallback_targets`].
pub(super) fn algebraic_block_measures<M: ImplicitProjectionModel + ?Sized>(
    model: &M,
    y: &[f64],
    (block, targets): (&solve::AlgebraicProjectionBlock, &[Option<usize>]),
    jacobian: &BlockJacobian,
    structure: Option<&solve::StructuralPattern>,
) -> BlockMeasures {
    let mut measures = BlockMeasures::default();
    measures.reset(model, y, (block, targets), jacobian, structure);
    measures
}

pub(super) fn initial_block_coordinate_scales<M: AlgebraicProjectionModel + ?Sized>(
    model: &M,
    y: &[f64],
    block: &solve::AlgebraicProjectionBlock,
) -> (Vec<f64>, Vec<f64>) {
    let variable_scales = block
        .y_indices
        .iter()
        .map(|&index| model_variable_scale(model, index, y[index]))
        .collect::<Vec<_>>();
    let fallback = block
        .rows
        .iter()
        .enumerate()
        .map(|(offset, &row)| {
            model
                .initial_target(row)
                .and_then(y_index_for_slot)
                .map_or_else(
                    || variable_scales.get(offset).copied().unwrap_or(1.0),
                    |index| model_variable_scale(model, index, y[index]),
                )
        })
        .collect();
    (variable_scales, fallback)
}

/// A direct initial equation can have an exactly representable solution
/// even when a one-ulp change in a state would exceed the tolerance. Try
/// to reach it before accounting for storage precision at the final point.
pub(super) enum InitialScaleUse {
    Iteration,
    Certification { tolerance: f64 },
}

/// Equilibrate the linear system by its Jacobian. A reconstructed coordinate
/// can impose a stricter scale for certifying convergence.
pub(super) struct InitialRowScales {
    pub(super) newton: Vec<f64>,
    bounded: Option<Vec<f64>>,
}

impl InitialRowScales {
    pub(super) fn convergence(&self) -> &[f64] {
        self.bounded.as_deref().unwrap_or(&self.newton)
    }

    pub(super) fn into_convergence(self) -> Vec<f64> {
        self.bounded.unwrap_or(self.newton)
    }
}

pub(super) fn initial_block_row_scales<M: AlgebraicProjectionModel + ?Sized>(
    model: &M,
    y: &[f64],
    block: &solve::AlgebraicProjectionBlock,
    jacobian: &BlockJacobian,
    (variables, fallback): (&[f64], &[f64]),
    structure: Option<&solve::StructuralPattern>,
    purpose: InitialScaleUse,
) -> InitialRowScales {
    let newton = jacobian_row_scales(jacobian, variables, fallback, structure);
    let mut bounded = None;
    for (offset, &row) in block.rows.iter().enumerate() {
        if let Some(index) = model.initial_coordinate_constraint(row) {
            let mut cap = model_variable_scale(model, index, y[index]);
            if let InitialScaleUse::Certification { tolerance } = purpose {
                let rounding =
                    row_rounding_error(jacobian, offset, (y, &block.y_indices), structure);
                cap = kernels::array_certification_cap(cap, rounding, tolerance, newton[offset]);
            }
            if cap < newton[offset] {
                bounded.get_or_insert_with(|| newton.clone())[offset] = cap;
            }
        }
    }
    InitialRowScales { newton, bounded }
}

/// The error a row carries because its unknowns are stored in `f64`: one unit
/// in the last place of each, through its coefficient. The rate of a pressure
/// of 1e5 with a slope of 4e5 moves by 6e-6 when the pressure moves by one
/// unit, so no iterate can meet a tolerance below that except by chance.
fn row_rounding_error(
    jacobian: &BlockJacobian,
    row: usize,
    (y, unknowns): (&[f64], &[usize]),
    structure: Option<&solve::StructuralPattern>,
) -> f64 {
    let mut error = 0.0;
    jacobian.visit_row(
        row,
        matching_pattern(jacobian, structure),
        &mut |column, value| {
            error = kernels::array_rounding_error(error, value, y[unknowns[column]]);
        },
    );
    error
}

pub(in crate::runtime) fn jacobian_row_scales(
    jacobian: &BlockJacobian,
    variable_scales: &[f64],
    fallback_scales: &[f64],
    structure: Option<&solve::StructuralPattern>,
) -> Vec<f64> {
    let mut scales = Vec::new();
    jacobian_row_scales_into(
        jacobian,
        variable_scales,
        fallback_scales,
        structure,
        &mut scales,
    );
    scales
}

pub(super) fn jacobian_row_scales_into(
    jacobian: &BlockJacobian,
    variable_scales: &[f64],
    fallback_scales: &[f64],
    structure: Option<&solve::StructuralPattern>,
    scales: &mut Vec<f64>,
) {
    scales.clear();
    scales.extend((0..jacobian.nrows()).map(|row| {
        let fallback = fallback_scales.get(row).copied().unwrap_or(1.0);
        jacobian_row_scale(jacobian, row, variable_scales, fallback, structure)
    }));
}

pub(super) fn algebraic_plan_row_scales<M: ImplicitProjectionModel>(
    model: &M,
    y: &[f64],
    p: &[f64],
    t: f64,
    plan: &solve::AlgebraicProjectionPlan,
) -> Result<Vec<f64>, RuntimeSolveError> {
    let mut scales = Vec::new();
    let mut work = BlockScales::default();
    let mut retained = None;
    for (block_index, block) in plan.blocks.scalar_blocks().iter().enumerate() {
        let structure = model.algebraic_projection_block_structure(block_index);
        let (jacobian, _) = algebraic_block_jacobian(model, (y, p, t), block, structure, retained)?;
        let (rows, _) = work.evaluate(
            model,
            y,
            (block, Some(&plan.blocks)),
            &jacobian,
            structure.map(solve::ColoredJacobianStructure::pattern),
        );
        scales.extend_from_slice(rows);
        retained = Some(jacobian);
    }
    Ok(scales)
}

pub(super) fn initial_residual_scales<M: AlgebraicProjectionModel>(
    model: &M,
    y: &[f64],
    p: &[f64],
    t: f64,
    plan: &solve::AlgebraicProjectionPlan,
    measured: &[Vec<f64>],
    tol: f64,
) -> Result<Vec<f64>, RuntimeSolveError> {
    let residual_len = model.initial_residual_len();
    let mut scales = (0..residual_len)
        .map(|row| {
            model
                .initial_target(row)
                .and_then(y_index_for_slot)
                .map_or(1.0, |index| model_variable_scale(model, index, y[index]))
        })
        .collect::<Vec<_>>();
    // Only the trailing, write-free run was measured at the final point.
    let blocks = plan.blocks.scalar_blocks();
    let first = blocks.len() - measured.len();
    for (block_index, block) in blocks.iter().enumerate() {
        let fresh;
        let block_scales = if block_index < first {
            let structure = model.initial_projection_block_structure(block_index);
            let jacobian = initial_block_jacobian(model, y, p, t, block, structure)?;
            let structure = structure.map(solve::ColoredJacobianStructure::pattern);
            let (variables, fallback) = initial_block_coordinate_scales(model, y, block);
            fresh = initial_block_row_scales(
                model,
                y,
                block,
                &jacobian,
                (&variables, &fallback),
                structure,
                InitialScaleUse::Certification { tolerance: tol },
            );
            fresh.convergence()
        } else {
            &measured[block_index - first]
        };
        for (&row, &scale) in block.rows.iter().zip(block_scales) {
            let Some(slot) = scales.get_mut(row) else {
                return Err(RuntimeSolveError::solve_ir(format!(
                    "initial projection scale references row {row}, but the model has only \
                     {residual_len} residual rows"
                )));
            };
            *slot = scale;
        }
    }
    Ok(scales)
}

/// The scaled Newton system of one projection block.
///
/// The Newton step is taken in scaled coordinates: `row_scales` conditions the
/// residual rows and `variable_scales` the unknowns, `structure` is the
/// compiler-derived sparsity that decides which linear kernel solves it, and
/// `tolerance` is the rank tolerance of the dense fallback. The six travel
/// together because a delta scaled by anything other than the scales its
/// Jacobian was formed with is not a Newton step for this block.
#[derive(Clone, Copy)]
pub(crate) struct ScaledNewtonSystem<'a> {
    pub(crate) jacobian: &'a BlockJacobian,
    pub(crate) residual: &'a [f64],
    pub(crate) row_scales: &'a [f64],
    pub(crate) variable_scales: &'a [f64],
    pub(crate) structure: Option<&'a solve::StructuralPattern>,
    pub(crate) tolerance: f64,
    /// A name for the Jacobian and both scale vectors together: two systems
    /// with the same revision hold bitwise the same three, so a factorization
    /// of one serves the other. `None` names nothing.
    pub(crate) revision: Option<&'a super::affine::Revision>,
}

impl ScaledNewtonSystem<'_> {
    pub(crate) fn solve(
        self,
        cache: Option<&std::cell::RefCell<SparseNewtonCache>>,
    ) -> Option<Vec<f64>> {
        let mut cache = cache.map(std::cell::RefCell::borrow_mut);
        scaled_newton_delta_impl(self, cache.as_deref_mut(), true)
    }
}

pub(crate) fn scaled_newton_delta(system: ScaledNewtonSystem<'_>) -> Option<Vec<f64>> {
    system.solve(None)
}

pub(crate) fn scaled_newton_delta_with_tearing(
    system: ScaledNewtonSystem<'_>,
    cache: &mut SparseNewtonCache,
    layout: &solve::AffineEliminationLayout,
) -> Option<Vec<f64>> {
    if system.structure != Some(layout.pattern())
        || system.jacobian.nrows() != system.residual.len()
        || system.jacobian.nrows() != system.row_scales.len()
        || system.jacobian.ncols() != system.variable_scales.len()
        || rumoca_eval_solve::projection_policy::affine_elimination_capacity(layout).is_none()
    {
        return None;
    }
    let rhs = scaled_newton_rhs(system.residual, system.row_scales)?;
    let delta = cache.solve_torn_scaled(
        system.jacobian,
        &rhs,
        (system.row_scales, system.variable_scales),
        layout,
        system.revision,
    )?;
    unscale_newton_delta(delta, system.variable_scales)
}

/// [`scaled_newton_delta_with_tearing`] through the block's torn system
/// issued at construction ([`SparseNewtonCache::for_block`]): the block's
/// own structure, pattern, and admission were proven there.
pub(crate) fn scaled_newton_delta_issued_torn(
    system: ScaledNewtonSystem<'_>,
    cache: &mut SparseNewtonCache,
    delta: &mut Vec<f64>,
) -> Option<()> {
    cache.solve_torn_issued(
        system.jacobian,
        system.residual,
        (system.row_scales, system.variable_scales),
        system.revision,
        delta,
    )
}

fn scaled_newton_rhs(residual: &[f64], row_scales: &[f64]) -> Option<Vec<f64>> {
    let mut rhs = vec![0.0; residual.len()];
    kernels::array_scale_residual(rhs.len(), residual, row_scales, &mut rhs)?;
    Some(rhs)
}

fn scaled_newton_delta_impl(
    system: ScaledNewtonSystem<'_>,
    mut cache: Option<&mut SparseNewtonCache>,
    allow_rank_deficient_fallback: bool,
) -> Option<Vec<f64>> {
    let ScaledNewtonSystem {
        jacobian,
        residual,
        row_scales,
        variable_scales,
        structure,
        tolerance,
        revision: _,
    } = system;
    if jacobian.nrows() != residual.len()
        || jacobian.nrows() != row_scales.len()
        || jacobian.ncols() != variable_scales.len()
    {
        return None;
    }
    let rhs = scaled_newton_rhs(residual, row_scales)?;
    let sparse = structure.and_then(|pattern| {
        matches!(
            select_linear_solve_kernel(jacobian.nrows(), pattern).ok(),
            Some(LinearSolveKernel::SparseCandidate)
        )
        .then(|| {
            sparse_scaled_newton_delta(
                jacobian,
                &rhs,
                row_scales,
                variable_scales,
                pattern,
                cache.as_deref_mut(),
            )
        })
        .flatten()
    });
    if let Some(scaled_delta) = sparse {
        return unscale_newton_delta(scaled_delta, variable_scales);
    }
    if let Some(cache) = cache {
        // The block cache keys its dense factorization on the exact Jacobian
        // and scale bits, so a fixed system (the affine solve and its
        // refinement) factors once and solves every residual bit-identically.
        let scaled_delta = cache.solve_dense_scaled(
            jacobian,
            &rhs,
            (row_scales, variable_scales),
            tolerance,
            allow_rank_deficient_fallback,
        )?;
        return unscale_newton_delta(scaled_delta, variable_scales);
    }
    let scaled_jacobian = scaled_jacobian(jacobian, row_scales, variable_scales);
    let direct = solve_square_newton_system(&scaled_jacobian, &rhs);
    let scaled_delta = if allow_rank_deficient_fallback {
        direct.or_else(|| scaled_jacobian.least_squares(&rhs, tolerance))?
    } else {
        direct?
    };
    unscale_newton_delta(scaled_delta, variable_scales)
}

fn solve_square_newton_system(matrix: &DenseMatrix, rhs: &[f64]) -> Option<Vec<f64>> {
    if matrix.nrows() != matrix.ncols() {
        return None;
    }
    matrix.clone().lu().solve(rhs)
}

pub(super) fn scaled_jacobian(
    jacobian: &BlockJacobian,
    row_scales: &[f64],
    variable_scales: &[f64],
) -> DenseMatrix {
    DenseMatrix::from_fn(
        jacobian.nrows(),
        jacobian.ncols(),
        scaled_entries(jacobian, row_scales, variable_scales),
    )
}

pub(super) fn scaled_entries<'a>(
    jacobian: &'a BlockJacobian,
    row_scales: &'a [f64],
    variable_scales: &'a [f64],
) -> impl Fn(usize, usize) -> f64 + 'a {
    move |row, column| {
        scaled_coefficient(
            jacobian[(row, column)],
            variable_scales[column],
            row_scales[row],
        )
    }
}

fn unscale_newton_delta(mut delta: Vec<f64>, variable_scales: &[f64]) -> Option<Vec<f64>> {
    kernels::array_unscale(delta.len(), &mut delta, variable_scales)?;
    Some(delta)
}

fn sparse_scaled_newton_delta(
    matrix: &BlockJacobian,
    rhs: &[f64],
    row_scales: &[f64],
    variable_scales: &[f64],
    structure: &solve::StructuralPattern,
    cache: Option<&mut SparseNewtonCache>,
) -> Option<Vec<f64>> {
    let dimension = matrix.nrows();
    if structure.rows() as usize != dimension || structure.columns() as usize != dimension {
        return None;
    }
    let mut local;
    let cache = match cache {
        Some(cache) => cache,
        None => {
            local = SparseNewtonCache::default();
            &mut local
        }
    };
    cache.solve_scaled(matrix, rhs, row_scales, variable_scales, structure)
}

#[cfg(test)]
pub(super) fn sparse_newton_delta(
    matrix: &DenseMatrix,
    rhs: &[f64],
    structure: &solve::StructuralPattern,
) -> Option<Vec<f64>> {
    let dimension = matrix.nrows();
    if structure.rows() as usize != dimension || structure.columns() as usize != dimension {
        return None;
    }
    let mut system =
        crate::sparse_lu::SparseLuSystem::new(dimension, structure.nonzero_coordinates())?;
    system.fill(|_, row, column| matrix[(row, column)]);
    system.refactor_if_changed().then(|| system.solve(rhs))?
}

/// `structure` when it is shaped like `jacobian`.
fn matching_pattern<'a>(
    jacobian: &BlockJacobian,
    structure: Option<&'a solve::StructuralPattern>,
) -> Option<&'a solve::StructuralPattern> {
    structure.filter(|pattern| {
        pattern.rows() as usize == jacobian.nrows()
            && pattern.columns() as usize == jacobian.ncols()
    })
}

/// One row's scale: its largest finite contribution `|J[row, column]| *
/// scale(column)`, or `fallback` when none is positive.
pub(super) fn jacobian_row_scale(
    jacobian: &BlockJacobian,
    row: usize,
    variable_scales: &[f64],
    fallback: f64,
    structure: Option<&solve::StructuralPattern>,
) -> f64 {
    RowMeasure::of(jacobian, row, variable_scales, structure).scale(fallback)
}

/// One pass over a Jacobian row's entries that can be nonzero.
#[derive(Clone, Copy, Default)]
pub(super) struct RowMeasure {
    /// The largest finite `|J[row, column]| * scale(column)`; zero without one.
    contribution: f64,
    /// The largest finite `|J[row, column]|`; zero without one.
    magnitude: f64,
    derived: bool,
}

impl RowMeasure {
    pub(super) fn of(
        jacobian: &BlockJacobian,
        row: usize,
        variable_scales: &[f64],
        structure: Option<&solve::StructuralPattern>,
    ) -> Self {
        Self::at_scales(jacobian, row, |column| variable_scales[column], structure)
    }

    fn at_scales(
        jacobian: &BlockJacobian,
        row: usize,
        variable_scale: impl Fn(usize) -> f64,
        structure: Option<&solve::StructuralPattern>,
    ) -> Self {
        let mut measure = Self::default();
        jacobian.visit_row(
            row,
            matching_pattern(jacobian, structure),
            &mut |column, value| measure.include(value, variable_scale(column)),
        );
        measure
    }

    /// The contribution of one stored coefficient at this direction's scale.
    pub(super) fn entry(coefficient: f64, scale: f64) -> Self {
        let mut measure = Self::default();
        measure.include(coefficient, scale);
        measure
    }

    fn include(&mut self, coefficient: f64, scale: f64) {
        (self.magnitude, self.contribution, self.derived) =
            kernels::array_measure(self.magnitude, self.contribution, coefficient, scale);
    }

    /// The row's scale: its largest contribution, or `fallback` when none
    /// is positive.
    pub(super) fn scale(self, fallback: f64) -> f64 {
        if self.derived() {
            self.contribution
        } else {
            fallback
        }
    }

    /// Whether the row's scale comes from a nonzero finite contribution
    /// rather than its fallback.
    pub(super) fn derived(self) -> bool {
        self.derived
    }

    /// Largest finite magnitude of the row over its structural entries
    /// (every column without a pattern).
    pub(super) fn magnitude(self) -> f64 {
        self.magnitude
    }
}

/// A fixed block Jacobian with the row scales it had at the arithmetic
/// origin, where every block unknown is zero.
pub(super) struct OriginRowScales<'a> {
    pub(super) jacobian: &'a BlockJacobian,
    pub(super) structure: Option<&'a solve::StructuralPattern>,
    pub(super) measures: &'a BlockMeasures,
    pub(super) unknowns: &'a [usize],
    pub(super) fallbacks: &'a [Option<usize>],
}

/// [`model_variable_scale`] of a coordinate with declared scale `declared`.
fn declared_variable_scale(declared: f64, current_value: f64) -> f64 {
    kernels::array_coordinate(declared, current_value, 0.0)
}

/// Whether `residual` converges under the row scales [`BlockScales::evaluate`]
/// gives at `y`, decided without forming every row scale.
///
/// A block unknown's scale `max(nominal, |y|)` never falls below its origin
/// value, and a row target outside the block keeps its value, so every
/// finite contribution `|J| * scale` is at least its origin value while no
/// contribution overflows (bounded by the row's largest magnitude times the
/// largest unknown scale). A row whose origin scale came from a nonzero
/// contribution, or which has no nonzero entry, and which is within
/// tolerance of that origin scale, therefore converges under its scale at
/// `y`; any other row forms that scale exactly. The decision equals
/// [`scaled_residual_converged`] over the full scales.
pub(super) fn origin_bounded_residual_converged<M: ImplicitProjectionModel>(
    model: &M,
    y: &[f64],
    origin: &OriginRowScales<'_>,
    residual: &[f64],
    tol: f64,
) -> bool {
    let measures = origin.measures;
    if residual.len() != measures.row_scales.len() {
        return false;
    }
    let variable_scale = |column: usize| {
        declared_variable_scale(measures.variable_scales[column], y[origin.unknowns[column]])
    };
    let largest = origin
        .unknowns
        .iter()
        .enumerate()
        .fold(0.0, |held, (column, &index)| {
            kernels::array_coordinate(measures.variable_scales[column], y[index], held)
        });
    // Only a row its origin scale does not bound forms its scale at `y`.
    for (row, &value) in residual.iter().enumerate() {
        if kernels::array_origin_accepted(
            measures.row_magnitudes[row],
            largest,
            measures.row_derived[row],
            value,
            measures.row_scales[row],
            tol,
        ) {
            continue;
        }
        let measure = RowMeasure::at_scales(origin.jacobian, row, variable_scale, origin.structure);
        let scale = if measure.derived() {
            measure.contribution
        } else if let Some(index) = origin.fallbacks[row] {
            model_variable_scale(model, index, y[index])
        } else {
            origin
                .unknowns
                .get(row)
                .map_or(1.0, |_| variable_scale(row))
        };
        if !kernels::array_accepts(value, scale, tol) {
            return false;
        }
    }
    true
}
