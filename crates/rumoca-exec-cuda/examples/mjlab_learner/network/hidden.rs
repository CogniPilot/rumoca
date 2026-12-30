// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fuse the hidden-layer ELU pullback with the first bias reduction.
//! The second pass consumes the original logical groups in the same order.

use super::{Buffer, Pass, ReductionLimits, Result, Reverse, launch};
use rumoca_exec_cuda::{CUfunction, CUstream};

const COLUMNS: u32 = 32;
const WORKERS: u32 = 4;
const BLOCK: u32 = COLUMNS * WORKERS;

fn partials(limits: &ReductionLimits, rows: u32, cols: u32) -> Result<Option<u32>> {
    let (workers, count) = limits.groups(rows, cols)?;
    Ok((workers == WORKERS && count > 1 && cols.is_multiple_of(COLUMNS)).then_some(count))
}

pub(super) struct Hidden<'a> {
    gather: CUfunction,
    finish: CUfunction,
    scratch: Buffer<'a>,
    groups: Vec<u32>,
}

impl<'a> Hidden<'a> {
    pub(super) fn new(pass: &Pass<'a>, rev: &Reverse) -> Result<Option<Self>> {
        let driver = pass.observations.driver;
        let Some(limits) = &rev.reductions else {
            return Ok(None);
        };
        if driver.optional_global_u32(rev.module, "MlpEluBiasV1")? != Some(1) {
            return Ok(None);
        }
        let mut groups = Vec::new();
        let mut capacity = 0;
        for layer in pass.layers.iter().take_while(|l| l.activation.is_some()) {
            let cols = u32::try_from(layer.bias.count)?;
            let Some(count) = partials(limits, pass.rows, cols)? else {
                return Ok(None);
            };
            capacity = capacity.max(
                count
                    .checked_mul(cols)
                    .ok_or("bias partial size overflow")?,
            );
            groups.push(count);
        }
        if capacity == 0 {
            return Ok(None);
        }
        Ok(Some(Self {
            gather: driver.get_function(rev.module, "mlp_elu_partials")?,
            finish: driver.get_function(rev.module, "mlp_bias_partials")?,
            scratch: Buffer::matrix(driver, 1, capacity)?,
            groups,
        }))
    }

    pub(super) fn backward(
        &self,
        stream: CUstream,
        index: usize,
        affine: &Buffer<'_>,
        upstream: &Buffer<'_>,
        grad: &Buffer<'_>,
        bias: &Buffer<'_>,
    ) -> Result<()> {
        let cols = u32::try_from(bias.count)?;
        let rows = u32::try_from(grad.count / bias.count)?;
        let tiles = cols / COLUMNS;
        let groups = self.groups[index];
        launch(
            grad.driver,
            self.gather,
            stream,
            tiles * groups,
            BLOCK,
            &[affine, upstream, grad, &self.scratch],
            &[rows, cols, groups],
        )?;
        launch(
            grad.driver,
            self.finish,
            stream,
            tiles,
            BLOCK,
            &[&self.scratch, bias],
            &[cols, groups],
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn validate_rows(groups: u32, rows: u32) {
        let mut visits = vec![0; rows as usize];
        let stride = WORKERS * groups;
        for lane in 0..stride {
            for start in (lane..rows).step_by((4 * stride) as usize) {
                for (j, r) in (start..rows).step_by(stride as usize).take(4).enumerate() {
                    assert_eq!((r / stride) % 4, j as u32);
                    visits[r as usize] += 1;
                }
            }
        }
        assert!(visits.iter().all(|&x| x == 1));
    }

    #[test]
    fn shared_partials_retain_the_original_rows_and_handle_tails() -> Result<()> {
        let limits = ReductionLimits {
            aligned: 984,
            paired: 492,
            unaligned: 246,
            partials: 1024,
        };
        for rows in [6, 192, 1019] {
            assert_eq!(partials(&limits, rows, 512)?, None);
        }
        for width in [1, 29] {
            assert_eq!(partials(&limits, 24576, width)?, None);
        }
        for width in [128, 256, 512] {
            for rows in [1024, 1031, 24576, 49152] {
                let groups = partials(&limits, rows, width)?.unwrap();
                assert_eq!(limits.groups(rows, width)?, (WORKERS, groups));
                validate_rows(groups, rows);
            }
        }
        Ok(())
    }
}
