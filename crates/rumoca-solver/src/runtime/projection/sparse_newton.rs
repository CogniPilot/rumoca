mod dense;
#[cfg(test)]
mod tests;
mod torn;

use rumoca_eval_solve::linalg::normalize;
use rumoca_ir_solve::StructuralPattern;

use super::affine::Revision;
use super::scaling::{scaled_coefficient, valid_variable_scale};
use crate::sparse_lu::SparseLuSystem;
pub(super) use torn::TornDirections;

/// The entire LU of a one-row square system is its finite, nonzero
/// coefficient. Substitution uses the same Modelica operation as ColumnLU.
#[derive(Clone, Copy)]
pub(super) struct ScalarPivot(f64);

impl ScalarPivot {
    pub(super) fn new(value: f64) -> Option<Self> {
        (value.is_finite() && value != 0.0).then_some(Self(value))
    }

    pub(super) fn solve_mut(self, rhs: &mut [f64]) -> bool {
        let [entry] = rhs else {
            return false;
        };
        *entry = normalize(*entry, self.0);
        true
    }
}

/// Primal and directional solves must admit exactly the same layouts.
pub(super) fn admitted_elimination(
    structure: &rumoca_ir_solve::ColoredJacobianStructure,
) -> Option<&rumoca_ir_solve::AffineEliminationLayout> {
    structure.affine_elimination().filter(|layout| {
        layout.pattern() == structure.pattern()
            && rumoca_eval_solve::projection_policy::affine_elimination_capacity(layout).is_some()
    })
}

#[derive(Clone, Default)]
pub(crate) struct SparseNewtonCache {
    system: Option<PreparedSparseSystem>,
    torn: torn::TornNewtonCache,
    dense: dense::DenseNewtonFactor,
    /// Only the owning block may reuse the origin workspace and its
    /// Jacobian, which is zero outside that block's structural pattern.
    affine_workspace: Option<Box<super::affine::AffineWorkspace>>,
    pub(super) torn_workspace: Option<Box<super::tearing::TornWorkspace>>,
}

impl SparseNewtonCache {
    /// The cache of one projection block. A block whose affine elimination
    /// layout is admitted (`projection_policy::affine_elimination_capacity`)
    /// and stated in the block's own pattern has its torn system issued here,
    /// once, rather than admitted and compared on every solve.
    pub(crate) fn for_block(structure: &rumoca_ir_solve::ColoredJacobianStructure) -> Self {
        let torn = admitted_elimination(structure).map_or_else(
            torn::TornNewtonCache::default,
            torn::TornNewtonCache::issued,
        );
        Self {
            torn,
            ..Self::default()
        }
    }

    pub(crate) fn has_issued_torn(&self) -> bool {
        self.torn.is_issued()
    }

    /// Issue the block's private snapshot from the same checked residual
    /// selection as its native entry.
    pub(crate) fn prepare_affine_replay(
        &mut self,
        programs: &rumoca_ir_solve::ScalarProgramBlock,
        block: &rumoca_ir_solve::AlgebraicProjectionBlock,
    ) {
        self.affine_workspace = super::affine::AffineWorkspace::with_replay(programs, block);
    }

    pub(super) fn solve_torn_issued(
        &mut self,
        source: &super::BlockJacobian,
        residual: &[f64],
        scales: (&[f64], &[f64]),
        revision: Option<&Revision>,
        delta: &mut Vec<f64>,
    ) -> Option<()> {
        self.torn
            .solve_issued(source, residual, scales, revision, delta)
    }

    pub(crate) fn take_affine_workspace(&mut self) -> Option<Box<super::affine::AffineWorkspace>> {
        self.affine_workspace.take()
    }

    pub(crate) fn retain_affine_workspace(
        &mut self,
        workspace: Box<super::affine::AffineWorkspace>,
    ) {
        self.affine_workspace = Some(workspace);
    }

    /// Dense scaled Newton solve reusing this block's factorization while
    /// its Jacobian and scales are bitwise unchanged.
    pub(super) fn solve_dense_scaled(
        &mut self,
        source: &super::BlockJacobian,
        rhs: &mut [f64],
        scales: (&[f64], &[f64]),
    ) -> bool {
        self.dense.solve(source, rhs, scales)
    }

    pub(super) fn solve_torn_scaled(
        &mut self,
        source: &super::BlockJacobian,
        rhs: &[f64],
        scales: (&[f64], &[f64]),
        layout: &rumoca_ir_solve::AffineEliminationLayout,
        revision: Option<&Revision>,
    ) -> Option<Vec<f64>> {
        self.torn
            .solve_scaled(source, rhs, scales, layout, revision)
    }

    /// Size of the current ready torn reduced system: issued plus promoted
    /// tears.
    #[cfg(test)]
    pub(crate) fn torn_reduced_size(&self) -> Option<usize> {
        self.torn.reduced_size()
    }

    pub(super) fn solve_scaled(
        &mut self,
        source: &super::BlockJacobian,
        rhs: &[f64],
        row_scales: &[f64],
        variable_scales: &[f64],
        pattern: &StructuralPattern,
    ) -> Option<Vec<f64>> {
        if self
            .system
            .as_ref()
            .is_none_or(|system| system.pattern != *pattern)
        {
            self.system = PreparedSparseSystem::new(source.nrows(), pattern);
        }
        self.system
            .as_mut()?
            .solve_scaled(source, rhs, row_scales, variable_scales)
    }
}

#[derive(Clone)]
struct PreparedSparseSystem {
    pattern: StructuralPattern,
    system: SparseLuSystem,
}

impl PreparedSparseSystem {
    fn new(dimension: usize, pattern: &StructuralPattern) -> Option<Self> {
        let system = SparseLuSystem::new(dimension, pattern.nonzero_coordinates())?;
        Some(Self {
            pattern: pattern.clone(),
            system,
        })
    }

    fn solve_scaled(
        &mut self,
        source: &super::BlockJacobian,
        rhs: &[f64],
        row_scales: &[f64],
        variable_scales: &[f64],
    ) -> Option<Vec<f64>> {
        self.system.fill(|_, row, column| {
            scaled_coefficient(
                source[(row, column)],
                variable_scales[column],
                row_scales[row],
            )
        });
        if !self.system.refactor_if_changed() {
            return None;
        }
        self.system.solve(rhs)
    }
}
