//! What the zero direction gives each block, for the directions that leave
//! the block's inputs alone.
//!
//! One block Jacobian of the initialization carries many directions through
//! the same algebraic blocks at one point, and a direction reaches only some
//! of them. A block that reads the bits the zero direction gave it evaluates
//! the same programs on the same numbers, so the zero direction's solution,
//! row scales and residual are its own, bit for bit. A block the zero
//! direction cannot solve (a non-finite partial, a singular matrix) is not
//! recorded, so every direction evaluates it and meets the same error. A block
//! that may not be evaluated once more, for it draws at random or may warn, is
//! never evaluated here.

use super::*;

/// The zero direction of one plan at one point.
pub(crate) struct UntouchedBlocks {
    /// The seed after the last block.
    seed: Vec<f64>,
    /// The plan's leading blocks, up to the first that shares nothing.
    blocks: Vec<UntouchedBlock>,
}

pub(crate) struct UntouchedBlock {
    /// Every seed index the block reads, its own unknowns among them, with
    /// the bits it held when the block was solved.
    reads: Box<[(usize, u64)]>,
    solution: Box<[f64]>,
    pub(super) row_scales: Box<[f64]>,
    pub(super) residual: Box<[f64]>,
}

impl UntouchedBlock {
    pub(super) fn write_solution(&self, block: &solve::AlgebraicProjectionBlock, seed: &mut [f64]) {
        for (&index, &value) in block.y_indices.iter().zip(&self.solution) {
            seed[index] = value;
        }
    }
}

impl UntouchedBlocks {
    /// Carry `seed`, the zero direction, through the plan once. A direction is
    /// compared with the recorded bits, so a seed that is only near its zero
    /// direction (update rows not applied) shares less and never wrongly.
    pub(crate) fn record<M: ImplicitProjectionModel>(
        point: &DirectionPoint<'_, M>,
        mut seed: Vec<f64>,
    ) -> Result<Self, RuntimeSolveError> {
        point.validate(&seed)?;
        point.clear_unknowns(&mut seed);
        let plan = point.plan.blocks.scalar_blocks();
        let mut blocks = Vec::with_capacity(plan.len());
        let mut sweep = DirectionSweep::default();
        for (index, block) in plan.iter().enumerate() {
            // Later blocks may read what an unsolved one leaves undefined.
            let Some(reads) = point.block_reads(index, block, &seed) else {
                break;
            };
            let first_scale = sweep.row_scales.len();
            if point
                .solve_block((index, block), &mut seed, &mut sweep, None)
                .is_err()
            {
                break;
            }
            blocks.push(UntouchedBlock {
                reads,
                solution: block.y_indices.iter().map(|&index| seed[index]).collect(),
                row_scales: sweep.row_scales[first_scale..].into(),
                residual: vec![0.0; block.rows.len()].into(),
            });
        }
        let mut run = RunDirection::default();
        let failed =
            blocks
                .iter_mut()
                .zip(plan.iter())
                .enumerate()
                .position(|(index, (known, block))| {
                    point
                        .direction((index, block), &seed, &mut run, &mut known.residual)
                        .is_err()
                });
        if let Some(failed) = failed {
            blocks.truncate(failed);
        }
        Ok(Self { seed, blocks })
    }

    /// The recorded block, when `seed` holds the bits it was solved from.
    pub(crate) fn solved(&self, block_index: usize, seed: &[f64]) -> Option<&UntouchedBlock> {
        self.blocks.get(block_index).filter(|known| {
            known
                .reads
                .iter()
                .all(|&(index, bits)| seed[index].to_bits() == bits)
        })
    }

    /// The recorded block, when `seed` holds the bits its residual was
    /// evaluated from.
    pub(super) fn settled(&self, block_index: usize, seed: &[f64]) -> Option<&UntouchedBlock> {
        self.blocks.get(block_index).filter(|known| {
            known
                .reads
                .iter()
                .all(|&(index, _)| seed[index].to_bits() == self.seed[index].to_bits())
        })
    }
}
