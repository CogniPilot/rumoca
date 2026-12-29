//! One immutable block matrix shared by its directional right-hand sides.
//!
//! A small or dense block factors its matrix densely once. A sparse candidate
//! block solves through its issued torn affine elimination when the shared
//! admission (`projection_policy::affine_elimination_capacity`) accepts it,
//! and otherwise through faer's sparse LU of its pattern. The torn system
//! binds the complete matrix once for all directions at this point;
//! a solve it declines is answered by the dense factorization and counted as
//! a [`ProjectionFallback::SeedDense`] fallback at the block's site.

use std::cell::{OnceCell, RefCell};

use super::sparse_newton::{TornDirections, admitted_elimination};
use super::*;
use rumoca_eval_solve::linalg::DenseLu;
use rumoca_eval_solve::tensor_policy::{LinearSolveKernel, select_linear_solve_kernel};

mod kernel;
pub(crate) use kernel::CoordinateKernel;

pub(crate) struct SeedBlockLinearization {
    solver: SeedSolver,
    jacobian: BlockJacobian,
    /// Only the fixed matrix coefficient is shared, never a direction's scale.
    singleton_magnitude: Option<f64>,
    #[cfg(rumoca_qualification)]
    qualification: (usize, f64),
}

enum SeedSolver {
    Dense(DenseLu),
    Structured(Box<StructuredSeed>),
}

struct StructuredSeed {
    kind: RefCell<StructuredSolve>,
    /// The dense factorization, formed only once a structured solve declines.
    dense: OnceCell<DenseLu>,
    site: Option<usize>,
}

enum StructuredSolve {
    Torn(TornDirections),
    Sparse {
        pattern: solve::StructuralPattern,
        cache: Box<SparseNewtonCache>,
        unit: Box<[f64]>,
    },
}

impl StructuredSolve {
    fn select(
        structure: Option<&solve::ColoredJacobianStructure>,
        jacobian: &BlockJacobian,
        previous: Option<TornDirections>,
    ) -> Option<Self> {
        let structure = structure?;
        let pattern = structure.pattern();
        let n = jacobian.nrows();
        if !jacobian.is_square()
            || pattern.rows() as usize != n
            || !matches!(
                select_linear_solve_kernel(n, pattern),
                Ok(LinearSolveKernel::SparseCandidate)
            )
        {
            return None;
        }
        if let Some(layout) = admitted_elimination(structure) {
            return TornDirections::bind(layout, jacobian, previous).map(Self::Torn);
        }
        Some(Self::Sparse {
            pattern: pattern.clone(),
            cache: Box::default(),
            unit: vec![1.0; n].into_boxed_slice(),
        })
    }

    fn solve_into(&mut self, matrix: &BlockJacobian, rhs: &[f64], solution: &mut Vec<f64>) -> bool {
        match self {
            Self::Torn(torn) => torn.solve_into(rhs, solution),
            Self::Sparse {
                pattern,
                cache,
                unit,
            } => {
                let Some(result) = cache.solve_scaled(matrix, rhs, unit, unit, pattern) else {
                    return false;
                };
                *solution = result;
                true
            }
        }
    }
}

impl SeedBlockLinearization {
    pub(crate) fn build(
        model: &dyn ImplicitProjectionModel,
        (block_index, site): (usize, Option<usize>),
        block: &solve::AlgebraicProjectionBlock,
        y: &[f64],
        args: AlgebraicProjectionArgs<'_>,
    ) -> Result<Self, RuntimeSolveError> {
        Self::rebuild(model, (block_index, site), block, y, args, None)
    }

    /// A retired point can donate storage. Always evaluate the Jacobian
    /// at the new point before binding any directional solve.
    pub(crate) fn rebuild(
        model: &dyn ImplicitProjectionModel,
        (block_index, site): (usize, Option<usize>),
        block: &solve::AlgebraicProjectionBlock,
        y: &[f64],
        args: AlgebraicProjectionArgs<'_>,
        previous: Option<Self>,
    ) -> Result<Self, RuntimeSolveError> {
        let structure = model.algebraic_projection_block_structure(block_index);
        let (storage, torn) = previous.map_or((None, None), Self::retire);
        let storage = initial::projection_storage(
            block.rows.len(),
            block.y_indices.len(),
            structure,
            storage,
        );
        let jacobian = initial::algebraic_block_jacobian_in(
            model,
            y,
            args.parameters,
            args.time,
            (&block.rows, &block.y_indices),
            structure,
            storage,
        )?;
        let solver = match StructuredSolve::select(structure, &jacobian, torn) {
            Some(kind) => SeedSolver::Structured(Box::new(StructuredSeed {
                kind: RefCell::new(kind),
                dense: OnceCell::new(),
                site,
            })),
            None => SeedSolver::Dense(jacobian.as_dense().into_owned().lu()),
        };
        let singleton_magnitude = (jacobian.shape() == (1, 1)).then(|| {
            let pattern = structure.map(solve::ColoredJacobianStructure::pattern);
            scaling::RowMeasure::of(&jacobian, 0, &[1.0], pattern).magnitude()
        });
        Ok(Self {
            solver,
            jacobian,
            singleton_magnitude,
            #[cfg(rumoca_qualification)]
            qualification: (block_index, args.time),
        })
    }

    fn retire(self) -> (Option<BlockJacobian>, Option<TornDirections>) {
        let torn = match self.solver {
            SeedSolver::Structured(seed) => match seed.kind.into_inner() {
                StructuredSolve::Torn(torn) => Some(torn),
                StructuredSolve::Sparse { .. } => None,
            },
            SeedSolver::Dense(_) => None,
        };
        (Some(self.jacobian), torn)
    }

    fn extend_row_scales(
        &self,
        model: &dyn ImplicitProjectionModel,
        block_index: usize,
        (block, owner): (
            &solve::AlgebraicProjectionBlock,
            Option<&solve::ProjectionBlocks>,
        ),
        seed: &[f64],
        out: &mut Vec<f64>,
    ) {
        if let ([index], Some(magnitude)) = (block.y_indices.as_slice(), self.singleton_magnitude) {
            let scale = model_variable_scale(model, *index, seed[*index]);
            let measure = scaling::RowMeasure::entry(magnitude, scale);
            if measure.derived() {
                out.push(measure.scale(scale));
                return;
            }
        }
        let structure = model.algebraic_projection_block_structure(block_index);
        let pattern = structure.map(solve::ColoredJacobianStructure::pattern);
        out.extend(algebraic_block_scales(model, seed, (block, owner), &self.jacobian, pattern).0)
    }

    pub(super) fn solve_into(&self, rhs: &[f64], solution: &mut Vec<f64>) -> bool {
        #[cfg(rumoca_qualification)]
        let _qualification = crate::qualification::enter(
            "algebraic-seed",
            self.qualification.1,
            self.qualification.0,
            0,
        );
        let seed = match &self.solver {
            SeedSolver::Dense(factor) => {
                if solution.len() != rhs.len() {
                    *solution = vec![0.0; rhs.len()];
                }
                solution.copy_from_slice(rhs);
                return factor.solve_mut(solution);
            }
            SeedSolver::Structured(seed) => seed,
        };
        let StructuredSeed { kind, dense, site } = &**seed;
        let _call = begin_block_call(*site, self.jacobian.nrows());
        if kind.borrow_mut().solve_into(&self.jacobian, rhs, solution) {
            return true;
        }
        note_block_fallback(*site, ProjectionFallback::SeedDense);
        let result = dense
            .get_or_init(|| self.jacobian.as_dense().into_owned().lu())
            .solve(rhs);
        if let Some(result) = result {
            *solution = result;
            true
        } else {
            false
        }
    }

    pub(super) fn trace_singular(
        &self,
        model: &dyn ImplicitProjectionModel,
        block_index: usize,
        block: &solve::AlgebraicProjectionBlock,
        y: &[f64],
        args: AlgebraicProjectionArgs<'_>,
        rhs: &[f64],
    ) {
        if !tracing::enabled!(target: "rumoca_solver::projection", tracing::Level::DEBUG) {
            return;
        }
        let variables = block
            .y_indices
            .iter()
            .map(|&index| model.variable_name_for_y_index(index))
            .collect::<Vec<_>>();
        tracing::debug!(
            target: "rumoca_solver::projection",
            block_index,
            rows = ?block.rows,
            y_indices = ?block.y_indices,
            variables = ?variables,
            matrix_rows = self.jacobian.nrows(),
            matrix_columns = self.jacobian.ncols(),
            matrix_column_major = ?self.jacobian.as_dense().as_slice(),
            rhs = ?rhs,
            point_y = ?y,
            parameters = ?args.parameters,
            time = args.time,
            "singular algebraic sensitivity block"
        );
    }
}

/// Block `block_index`'s rows' directional derivatives along `v`, in
/// block row order: the fused block entry when the model has one, else the
/// per-row evaluation.
fn write_block_direction(
    model: &dyn ImplicitProjectionModel,
    (y, p, t): (&[f64], &[f64], f64),
    v: &[f64],
    (block_index, block): (usize, &solve::AlgebraicProjectionBlock),
    context: &str,
    out: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    assert_eq!(out.len(), block.rows.len());
    out.fill(0.0);
    if model.eval_block_jacobian_v(block_index, (y, p, t), v, out) {
        #[cfg(debug_assertions)]
        {
            let rows = implicit_selected_jacobian_v_rows(model, y, p, t, v, &block.rows, context)?;

            assert_same_bits(
                out,
                &rows,
                "a fused block directional derivative is its rows' bit for bit",
            );
        }
        return Ok(());
    }
    write_selected_jacobian_rows(model, (y, p, t), v, &block.rows, context, out)
}

pub(crate) fn project_algebraic_seed_with_plan<M: ImplicitProjectionModel>(
    model: &M,
    plan: &solve::AlgebraicProjectionPlan,
    y: &[f64],
    (args, singular_mode): (AlgebraicProjectionArgs<'_>, SingularModeNames<'_>),
    seed: &mut [f64],
    kernel: Option<&mut CoordinateKernel>,
) -> Result<(), RuntimeSolveError> {
    validate_projection_plan_if_needed(model, plan, args.state_count, y.len())?;
    if seed.len() < y.len() {
        return Err(RuntimeSolveError::solve_ir(format!(
            "algebraic projection seed buffer has length {}, but requires at least {}",
            seed.len(),
            y.len()
        )));
    }
    rollback::project(model.projection_rollback(), plan, seed, |seed| {
        for block in plan.blocks.scalar_blocks() {
            for &y_index in &block.y_indices {
                seed[y_index] = 0.0;
            }
        }
        solve_direction(model, plan, y, (args, singular_mode), seed, kernel)
    })
}

/// Keep one pair of buffers for successive blocks of the same size. A
/// direction always evaluates its own right-hand sides, row scales and
/// complete residual, even when the block factors are shared.
fn solve_direction<M: ImplicitProjectionModel>(
    model: &M,
    plan: &solve::AlgebraicProjectionPlan,
    y: &[f64],
    (args, singular_mode): (AlgebraicProjectionArgs<'_>, SingularModeNames<'_>),
    seed: &mut [f64],
    mut kernel: Option<&mut CoordinateKernel>,
) -> Result<(), RuntimeSolveError> {
    let mut row_scales = Vec::new();
    let mut rhs = Vec::<f64>::new();
    let mut solution = Vec::<f64>::new();
    for (block_index, block) in plan.blocks.scalar_blocks().iter().enumerate() {
        if block.rows.len() != rhs.len() {
            rhs = vec![0.0; block.rows.len()];
        }
        write_block_direction(
            model,
            (y, args.parameters, args.time),
            seed,
            (block_index, block),
            "algebraic seed projection",
            rhs.as_mut_slice(),
        )?;
        let linearization = model.algebraic_seed_linearization(block_index, block, y, args)?;
        rhs.iter_mut().for_each(|v| *v = -*v);
        if !linearization.solve_into(&rhs, &mut solution) {
            let failure = match singular_mode(block, args.parameters) {
                Some((unknowns, mode)) => RuntimeSolveError::SingularActiveMode { unknowns, mode },
                None => RuntimeSolveError::DirectionalDerivativeUnavailable {
                    reason: singular_block_reason(model, block),
                },
            };
            let Some(kernel) = kernel
                .as_deref_mut()
                .filter(|_| model.algebraic_projection_block_is_affine(block_index))
            else {
                linearization.trace_singular(model, block_index, block, y, args, &rhs);
                return Err(failure);
            };
            kernel.admit(
                &linearization.jacobian,
                &block.y_indices,
                &rhs,
                &mut solution,
                failure,
            )?;
        }
        for (y_index, value) in block
            .y_indices
            .iter()
            .copied()
            .zip(solution.iter().copied())
        {
            if !value.is_finite() {
                return Err(RuntimeSolveError::DirectionalDerivativeUnavailable {
                    reason: format!(
                        "algebraic projection produced a non-finite sensitivity for y[{y_index}]"
                    ),
                });
            }
            seed[y_index] = value;
        }
        linearization.extend_row_scales(
            model,
            block_index,
            (block, Some(&plan.blocks)),
            seed,
            &mut row_scales,
        );
    }
    certify_with_refinement(model, plan, y, args, seed, row_scales)
}

fn certify_with_refinement<M: ImplicitProjectionModel>(
    model: &M,
    plan: &solve::AlgebraicProjectionPlan,
    y: &[f64],
    args: AlgebraicProjectionArgs<'_>,
    seed: &mut [f64],
    mut row_scales: Vec<f64>,
) -> Result<(), RuntimeSolveError> {
    let mut residual = vec![0.0; row_scales.len()];
    for iteration in 0..=2 {
        let mut remaining = residual.as_mut_slice();
        for (index, block) in plan.blocks.scalar_blocks().iter().enumerate() {
            let (output, tail) = remaining.split_at_mut(block.rows.len());
            write_block_direction(
                model,
                (y, args.parameters, args.time),
                seed,
                (index, block),
                "algebraic projection sensitivity",
                output,
            )?;
            remaining = tail;
        }
        if scaled_residual_converged(&residual, &row_scales, args.tolerance) {
            return Ok(());
        }
        if iteration == 2 {
            return Err(projection_error_for_rows(
                model,
                "algebraic projection sensitivity did not satisfy the selected residual system",
                &projection_rows(plan),
                &residual,
                &row_scales,
                args.tolerance,
            ));
        }
        let mut refined_scales = Vec::with_capacity(row_scales.len());
        for (index, block) in plan.blocks.scalar_blocks().iter().enumerate() {
            let rows = refined_scales.len()..refined_scales.len() + block.rows.len();
            let source = if iteration == 0
                || scaled_residual_converged(
                    &residual[rows.clone()],
                    &row_scales[rows],
                    args.tolerance,
                ) {
                Refinement::Assembled
            } else {
                Refinement::SeededColumns
            };
            let linearization = model.algebraic_seed_linearization(index, block, y, args)?;
            refine_direction(model, (index, block), &linearization, y, args, seed, source)?;
            linearization.extend_row_scales(
                model,
                index,
                (block, Some(&plan.blocks)),
                seed,
                &mut refined_scales,
            );
        }
        row_scales = refined_scales;
    }
    unreachable!("bounded refinement returns its final residual check")
}

/// A unit column multiplied by its seed can lose a different number of
/// significant digits than the same program run at the requested magnitude.
/// Re-evaluate the columns of a block that still fails after ordinary
/// refinement. Both forms keep the combined JVP as an independent certificate.
enum Refinement {
    Assembled,
    SeededColumns,
}

fn refine_direction<M: ImplicitProjectionModel>(
    model: &M,
    (block_index, block): (usize, &solve::AlgebraicProjectionBlock),
    linearization: &SeedBlockLinearization,
    y: &[f64],
    args: AlgebraicProjectionArgs<'_>,
    seed: &mut [f64],
    source: Refinement,
) -> Result<(), RuntimeSolveError> {
    let mut inputs = seed.to_vec();
    for &index in &block.y_indices {
        inputs[index] = 0.0;
    }
    // Later blocks see corrected predecessor directions in their RHS.
    let mut base = vec![0.0; block.rows.len()];
    write_block_direction(
        model,
        (y, args.parameters, args.time),
        &inputs,
        (block_index, block),
        "algebraic sensitivity refinement rhs",
        base.as_mut_slice(),
    )?;
    let values = block
        .y_indices
        .iter()
        .map(|&index| seed[index])
        .collect::<Vec<_>>();
    let mut residual = match source {
        Refinement::Assembled => {
            for (value, update) in base
                .iter_mut()
                .zip(linearization.jacobian.mul_vector(&values))
            {
                *value += update;
            }
            base
        }
        Refinement::SeededColumns => {
            inputs.fill(0.0);
            let mut column = vec![0.0; block.rows.len()];
            for &index in &block.y_indices {
                if seed[index] == 0.0 {
                    continue;
                }
                inputs[index] = seed[index];
                write_block_direction(
                    model,
                    (y, args.parameters, args.time),
                    &inputs,
                    (block_index, block),
                    "algebraic sensitivity refinement column",
                    column.as_mut_slice(),
                )?;
                inputs[index] = 0.0;
                for (value, update) in base.iter_mut().zip(&column) {
                    *value += update;
                }
            }
            base
        }
    };
    if residual.iter().all(|&value| value == 0.0) {
        return Ok(());
    }
    let mut correction = values;
    residual.iter_mut().for_each(|entry| *entry = -*entry);
    if !linearization.solve_into(&residual, &mut correction) {
        return Err(RuntimeSolveError::DirectionalDerivativeUnavailable {
            reason: "algebraic projection sensitivity matrix is singular during refinement".into(),
        });
    }
    for (&index, correction) in block.y_indices.iter().zip(correction.iter()) {
        let value = seed[index] + correction;
        if !value.is_finite() {
            return Err(RuntimeSolveError::DirectionalDerivativeUnavailable {
                reason: format!(
                    "algebraic projection produced a non-finite sensitivity for y[{index}]"
                ),
            });
        }
        seed[index] = value;
    }
    Ok(())
}
