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

impl RefreshProjectionModel<'_> {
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
