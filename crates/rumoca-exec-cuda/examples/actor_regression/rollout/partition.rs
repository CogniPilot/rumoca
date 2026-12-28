// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{A, Float, Matrix, Plan, Ptr, Result, U};

pub(super) struct Partition {
    rows: u32,
    cols: u32,
    k: u32,
    pieces: u32,
    tile: u32,
    transpose: bool,
    weights: Ptr,
    inputs: Ptr,
    partials: Ptr,
}

impl Partition {
    pub(super) fn new(
        schedule: &super::schedule::Schedule,
        rows: u32,
        cols: u32,
        k: u32,
        transpose: bool,
        mut alloc: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Option<Self>> {
        let Some(pieces) = schedule.parts(rows, cols, k, transpose) else {
            return Ok(None);
        };
        let tile = k.div_ceil(pieces).next_multiple_of(8);
        let mut buffer = |a: u32, b: u32, bytes: usize| -> Result<Ptr> {
            let size = a
                .checked_mul(b)
                .and_then(|x| x.checked_mul(pieces))
                .ok_or("partition indexing overflow")?;
            alloc(
                (size as usize)
                    .checked_mul(bytes)
                    .ok_or("allocation overflow")?,
            )
        };
        Ok(Some(Self {
            rows,
            cols,
            k,
            pieces,
            tile,
            transpose,
            weights: buffer(cols, tile, 2)?,
            inputs: buffer(rows, tile, 2)?,
            partials: buffer(rows, cols, 4)?,
        }))
    }

    fn stage(
        &self,
        plan: &mut Plan<'_>,
        src: Ptr,
        dst: Ptr,
        outer: u32,
        inner: bool,
    ) -> Result<()> {
        let n = outer * self.tile * self.pieces;
        plan.map(
            "fit_partition",
            n,
            vec![
                A(src),
                A(dst),
                U(outer),
                U(self.k),
                U(self.tile),
                U(n),
                U(inner.into()),
            ],
        )
    }

    pub(super) fn pack(&self, plan: &mut Plan<'_>, weights: Ptr) -> Result<()> {
        self.stage(plan, weights, self.weights, self.cols, self.transpose)
    }

    pub(super) fn launch(&self, plan: &mut Plan<'_>, x: Ptr, y: Ptr, state: Ptr) -> Result<()> {
        self.stage(plan, x, self.inputs, self.rows, true)?;
        let (m, k, n) = (self.rows, self.tile, self.cols);
        let b = self.weights;
        let weights = if self.transpose {
            Matrix::new(b, n, k).transpose()
        } else {
            Matrix::new(b, k, n)
        };
        plan.grouped(
            [
                Matrix::new(self.inputs, m, k),
                weights,
                Matrix::new(self.partials, m, n).stored(Float),
            ],
            self.pieces,
        );
        plan.map(
            "fit_join",
            m * n,
            vec![A(self.partials), A(y), U(m * n), U(self.pieces), A(state)],
        )
    }
}
