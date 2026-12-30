//! Numerical matrices for one exact point of the runtime's issued block catalog.

use super::*;
use crate::runtime::projection::{AlgebraicProjectionArgs, SeedBlockLinearization};
use std::cell::RefMut;

#[derive(Default)]
pub(super) struct SeedProjectionCache {
    key: PointBits,
    blocks: Vec<SeedSlot>,
}

#[derive(Default)]
enum SeedSlot {
    #[default]
    Empty,
    Current(Rc<SeedBlockLinearization>),
    Retired(Rc<SeedBlockLinearization>),
}

impl SeedSlot {
    fn retire(&mut self) {
        if let Self::Current(active) = self {
            *self = Self::Retired(Rc::clone(active));
        }
    }
}

impl Clone for SeedProjectionCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl SeedProjectionCache {
    pub(super) fn at_point<'a>(
        cache: &'a RefCell<Self>,
        lin: AlgebraicLinearization<'_>,
        y: &[f64],
        block_count: usize,
    ) -> RefMut<'a, Self> {
        let mut point = cache.borrow_mut();
        let inputs = RowEvalPoint {
            y,
            p: lin.params,
            t: lin.t,
        };
        if !point.key.matches(inputs) {
            point.key.record(inputs);
            point.blocks.iter_mut().for_each(SeedSlot::retire);
            point.blocks.resize_with(block_count, SeedSlot::default);
        }
        point
    }

    pub(super) fn clear(&mut self) {
        self.blocks.fill_with(SeedSlot::default);
    }
}

/// Per issued block, the seeds its rows read.
pub(super) type BlockSeedInputs = Rc<[Option<Box<[usize]>>]>;

/// The seeds each issued block's rows read in `jacobian_v`; `None` for a
/// block whose evaluation one success cannot stand for.
fn block_seed_inputs(
    plan: &solve::AlgebraicProjectionPlan,
    structures: &[solve::ColoredJacobianStructure],
    jacobian_v: &DirectionalProgram,
) -> BlockSeedInputs {
    let blocks = plan.blocks.scalar_blocks();
    blocks
        .iter()
        .enumerate()
        .map(|(index, block)| {
            structures
                .get(index)
                .filter(|structure| structure.linearization_is_repeatable())?;
            let mut reads = Vec::new();
            for &row in &block.rows {
                reads.extend(jacobian_v.source().reusable_seed_reads(row)?);
            }
            reads.sort_unstable();
            reads.dedup();
            Some(reads.into_boxed_slice())
        })
        .collect()
}

impl RefreshProjectionModel<'_> {
    /// The plan of the issued blocks' declaration runs, for the complete
    /// directional program it is derived over; `None` for a model that
    /// evaluates any other program.
    pub(super) fn issued_runs(&self) -> Option<&solve::RunTangentPlan> {
        let ProjectionJacobian::SolverYAndParameters(owner) = self.jacobian_v else {
            return None;
        };
        let scalar = self.runtime.scalar;
        if !std::ptr::eq(owner, &scalar.implicit_jacobian_v) {
            return None;
        }
        let continuous = &self.runtime.model.problem.continuous;
        Some(scalar.algebraic_run_tangents.get_or_init(|| {
            owner
                .source()
                .run_tangents(&continuous.algebraic_projection_plan)
        }))
    }

    /// The group of block `block_index` of this model's plan among the
    /// groups of [`Self::issued_runs`].
    pub(super) fn issued_run(&self, block_index: usize) -> Option<usize> {
        let issued = self.block_indices.get(block_index).copied()?;
        self.issued_runs()?.group_of(issued)
    }

    pub(super) fn issued_seed_inputs(&self, block_index: usize) -> Option<&[usize]> {
        let ProjectionJacobian::SolverYAndParameters(owner) = self.jacobian_v else {
            return None;
        };
        let scalar = self.runtime.scalar;
        if !std::ptr::eq(owner, &scalar.implicit_jacobian_v) {
            return None;
        }
        let issued = self.block_indices.get(block_index).copied()?;
        scalar
            .algebraic_seed_inputs
            .get_or_init(|| {
                block_seed_inputs(
                    &self
                        .runtime
                        .model
                        .problem
                        .continuous
                        .algebraic_projection_plan,
                    scalar.continuous_structural.algebraic_projection(),
                    owner,
                )
            })
            .get(issued)?
            .as_deref()
    }

    pub(super) fn seed_block_linearization(
        &self,
        block_index: usize,
        block: &solve::AlgebraicProjectionBlock,
        y: &[f64],
        args: AlgebraicProjectionArgs<'_>,
    ) -> Result<Rc<SeedBlockLinearization>, RuntimeSolveError> {
        let issued_index = self.block_indices.get(block_index).copied().filter(|_| {
            self.algebraic_projection_block_structure(block_index)
                .is_some_and(solve::ColoredJacobianStructure::linearization_is_repeatable)
        });
        if let (Some(index), Some(cache)) = (issued_index, &self.seed_linearizations) {
            let mut cache = cache.borrow_mut();
            let entry = cache.blocks.get_mut(index).ok_or_else(|| {
                RuntimeSolveError::solve_ir("seed linearization has no issued block slot")
            })?;
            let previous = match std::mem::take(entry) {
                SeedSlot::Current(active) => {
                    *entry = SeedSlot::Current(Rc::clone(&active));
                    return Ok(active);
                }
                SeedSlot::Retired(old) => Rc::into_inner(old),
                SeedSlot::Empty => None,
            };
            let linearization = Rc::new(SeedBlockLinearization::rebuild(
                self,
                (block_index, self.projection_site(block_index)),
                block,
                y,
                args,
                previous,
            )?);
            *entry = SeedSlot::Current(Rc::clone(&linearization));
            return Ok(linearization);
        }
        SeedBlockLinearization::build(
            self,
            (block_index, self.projection_site(block_index)),
            block,
            y,
            args,
        )
        .map(Rc::new)
    }
}
