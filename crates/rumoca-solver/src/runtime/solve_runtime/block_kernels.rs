//! One native call per affine block pass. Solve IR places the selected
//! results in block order, followed by any unused outputs of their programs.

use std::cell::{LazyCell, RefCell};
use std::rc::Rc;

use rumoca_ir_solve as solve;

use crate::runtime::projection::SparseNewtonCache;

use super::{
    CompiledSolveExpression, CompiledSolveJacobianExpression, ProgramAnalysis,
    SolveExecutionBackend,
};

/// The fused kernels of one affine projection block.
#[derive(Default)]
pub(crate) struct BlockKernels {
    residual: Option<Entry<dyn CompiledSolveExpression>>,
    jacobian_v: Option<Entry<dyn CompiledSolveJacobianExpression>>,
    rows: usize,
    staged: RefCell<Vec<f64>>,
}

struct Entry<C: ?Sized> {
    code: Rc<C>,
    outputs: usize,
}

impl<C: ?Sized> Entry<C> {
    fn prepare(
        programs: solve::ScalarProgramBlock,
        compile: impl FnOnce(solve::ScalarProgramBlock) -> Option<Rc<C>>,
    ) -> Option<Self> {
        let outputs = programs.output_count();
        let code = compile(programs)?;
        Some(Self { code, outputs })
    }
}

/// The programs and compiled owners the kernels are built from.
pub(super) struct BlockKernelSources<'a> {
    pub(super) owners: &'a solve::ContinuousRefreshOwners,
    pub(super) plan: &'a solve::AlgebraicProjectionPlan,
    /// The compiled canonical residual and its scalar programs.
    pub(super) residual: (ProgramAnalysis<'a>, &'a solve::ScalarProgramBlock),
    /// The compiled complete directional programs (over `[solver Y | parameter]`
    /// seeds) of the implicit rows.
    pub(super) jacobian_v: Option<(ProgramAnalysis<'a>, &'a solve::ScalarProgramBlock)>,
}

impl BlockKernels {
    /// Whether the block's residual passes run through its fused kernel.
    pub(crate) fn has_residual(&self) -> bool {
        self.residual.is_some()
    }

    /// The block residual at `(y, p, t)` into `out`, in block row order.
    /// `false`, with `out` unspecified, leaves the residual to the per-row
    /// evaluation: the block has no residual kernel, or the compiled call
    /// failed or produced a non-finite value, which the per-row evaluation
    /// reports with its row diagnostics.
    pub(crate) fn eval_residual(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
    ) -> bool {
        let Some(entry) = &self.residual else {
            return false;
        };
        self.staged_call(out, entry.outputs, |staged| {
            entry.code.call(y, p, t, tables, staged).is_ok()
        })
    }

    /// The block rows' directional derivatives at `(y, p, t)` along
    /// `seed` into `out`, in block row order, as [`Self::eval_residual`].
    pub(crate) fn eval_jacobian_v(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        seed: &[f64],
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
    ) -> bool {
        let Some(entry) = &self.jacobian_v else {
            return false;
        };
        self.staged_call(out, entry.outputs, |staged| {
            entry.code.call(y, p, t, seed, tables, staged).is_ok()
        })
    }

    /// Publish `call`'s outputs only when it succeeds with finite values.
    fn staged_call(
        &self,
        out: &mut [f64],
        outputs: usize,
        call: impl FnOnce(&mut [f64]) -> bool,
    ) -> bool {
        if self.rows != out.len() || outputs < self.rows {
            return false;
        }
        let Ok(mut staged) = self.staged.try_borrow_mut() else {
            return false;
        };
        staged.resize(outputs, 0.0);
        if !call(&mut staged) || staged.iter().any(|value| !value.is_finite()) {
            return false;
        }
        out.copy_from_slice(&staged[..self.rows]);
        true
    }
}

/// The kernels of every affine projection block with more than one row,
/// aligned with `plan.blocks`; `None` without a backend and for a block that
/// gets neither kernel.
pub(super) fn block_kernels(
    sources: &BlockKernelSources<'_>,
    backend: Option<&dyn SolveExecutionBackend>,
    caches: &mut [RefCell<SparseNewtonCache>],
) -> Box<[Option<Rc<BlockKernels>>]> {
    let residual_source = LazyCell::new(|| kernel_source(sources.residual));
    let jacobian_source = LazyCell::new(|| sources.jacobian_v.and_then(kernel_source));
    sources
        .plan
        .blocks
        .scalar_blocks()
        .iter()
        .enumerate()
        .map(|(index, block)| {
            let backend = backend?;
            if block.rows.len() < 2 || !sources.owners.algebraic_projection_block_is_affine(index) {
                return None;
            }
            let residual = residual_source.as_ref().and_then(|source| {
                let programs = source.for_rows(&block.rows)?;
                if let Some(cache) = caches.get_mut(index) {
                    cache.get_mut().prepare_affine_replay(&programs, block);
                }
                Entry::prepare(programs, |programs| {
                    backend.compile_expression_batch(programs).ok().flatten()
                })
            });
            let jacobian_v = jacobian_source.as_ref().and_then(|source| {
                Entry::prepare(source.for_rows(&block.rows)?, |programs| {
                    backend.compile_jacobian_expression(&programs).ok()
                })
            });
            (residual.is_some() || jacobian_v.is_some()).then(|| {
                Rc::new(BlockKernels {
                    residual,
                    jacobian_v,
                    rows: block.rows.len(),
                    staged: RefCell::new(Vec::with_capacity(block.rows.len())),
                })
            })
        })
        .collect()
}

fn kernel_source<'a>(
    (analysis, canonical): (ProgramAnalysis<'_>, &'a solve::ScalarProgramBlock),
) -> Option<solve::ProjectionKernelSource<'a>> {
    analysis
        .shares_program_owner(canonical)
        .then(|| solve::ProjectionKernelSource::new(canonical))
}
