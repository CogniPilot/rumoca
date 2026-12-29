// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Muon on hidden matrices and Nesterov Adam elsewhere for the policy.
//! The critic uses Adam. A minibatch replay advances one shared optimizer clock.

use super::{
    A, F, Layer, Matrix, Plan, Pool, Ptr, Result, Storage, U, Weights, channels, hidden, offset,
};
const TILES: u32 = 1024;

pub(crate) struct Optimizer {
    pub(crate) gradient: Ptr,
    pub(crate) ids: Ptr,
    pub(crate) draws: Ptr,
    pub(crate) schedule: Ptr,
    pub(crate) loss: Ptr,
    pub(crate) total: Ptr,
    pub(crate) steps: u32,
    pub(crate) batch: u32,
    rate: Ptr,
    step: Ptr,
    partial: Ptr,
    next: Ptr,
    m: Ptr,
    v: Ptr,
    matrix: [Ptr; 4],
}

fn zeros(pool: &mut Pool<'_>, count: u32) -> Result<Ptr> {
    let x = pool.bytes(4 * count as usize)?;
    pool.driver()
        .copy_bytes_h2d(x, &vec![0; 4 * count as usize])?;
    Ok(x)
}

impl Optimizer {
    pub(crate) fn new(pool: &mut Pool<'_>, w: &Weights, batch: u32, steps: u32) -> Result<Self> {
        let n = &w.network;
        let mut matrix = [0; 4];
        if n.decoder != 0 {
            let size = n.layers.iter().map(|l| l.weights()).max().unwrap();
            for ptr in &mut matrix {
                *ptr = pool.bytes(4 * size as usize)?;
            }
        }
        Ok(Self {
            gradient: pool.bytes(4 * w.len() as usize)?,
            ids: pool.bytes(4 * batch as usize)?,
            draws: pool.bytes(4 * (steps * batch) as usize)?,
            schedule: pool.bytes(4 * steps as usize)?,
            loss: pool.bytes(4 * (batch * n.actions) as usize)?,
            total: pool.bytes(4)?,
            steps,
            batch,
            rate: pool.bytes(8)?,
            step: zeros(pool, 1)?,
            partial: pool.bytes(8 * TILES as usize)?,
            next: pool.bytes(8)?,
            m: zeros(pool, w.len())?,
            v: zeros(pool, w.len())?,
            matrix,
        })
    }

    pub(crate) fn select(&self, p: &mut Plan<'_>, w: &Weights) -> Result<()> {
        let last = w.network.layers.last().unwrap();
        p.map(
            "fit_select",
            self.batch,
            vec![
                A(self.draws),
                A(self.ids),
                A(self.schedule),
                A(self.rate),
                U(self.batch),
                U(self.steps),
                A(self.step),
                F(256. / last.inputs as f32),
            ],
        )
    }

    pub(crate) fn update(&self, p: &mut Plan<'_>, w: &Weights) -> Result<()> {
        let actor = w.network.decoder != 0;
        let beta = if actor { 0.95 } else { 0.999 };
        p.grid(
            "fit_sum",
            [TILES, 1, 1],
            vec![
                A(self.loss),
                A(self.gradient),
                A(self.partial),
                U(self.batch * w.network.actions),
                U(w.len()),
            ],
        )?;
        p.grid(
            "fit_summary_at",
            [1, 1, 1],
            vec![
                A(self.partial),
                A(self.total),
                A(w.state),
                U(TILES),
                U(1),
                A(self.step),
                F(0.9),
                F(beta),
            ],
        )?;
        if actor {
            // Identical scalar arguments on one thread.
            p.grid(
                "fit_lookahead",
                [1, 1, 1],
                vec![A(self.step), A(self.next), A(w.state)],
            )?;
        }
        for (i, &l) in w.network.layers.iter().enumerate() {
            let inner = hidden(l) && i != 0 && i != w.network.decoder;
            if actor {
                self.actor(p, w, l, inner)?;
            } else {
                self.value(p, w, l)?;
            }
        }
        w.pack(p, false)?;
        p.grid("fit_tick", [1, 1, 1], vec![A(self.step)])
    }

    fn value(&self, p: &mut Plan<'_>, w: &Weights, l: Layer) -> Result<()> {
        // The first layer and hidden layer of the value MLP have unit multiplier.
        for (start, len, head) in [
            (l.start, l.weights(), !hidden(l)),
            (l.start + l.weights(), channels(l), false),
        ] {
            p.map(
                "fit_advance_at",
                len,
                vec![
                    A(offset(self.gradient, start)),
                    A(offset(w.values, start)),
                    A(offset(self.m, start)),
                    A(offset(self.v, start)),
                    A(w.state),
                    U(len),
                    A(offset(self.rate, head.into())),
                    F(0.9),
                    F(0.999),
                    F(1e-8),
                    F(1.),
                    F(0.),
                ],
            )?;
        }
        Ok(())
    }

    fn actor(&self, p: &mut Plan<'_>, w: &Weights, l: Layer, inner: bool) -> Result<()> {
        let size = l.weights() + channels(l);
        let scale = if hidden(l) {
            1.
        } else {
            256. / l.inputs as f32
        };
        p.map(
            "fit_momentum",
            size,
            vec![
                A(offset(self.gradient, l.start)),
                A(offset(w.values, l.start)),
                A(offset(self.m, l.start)),
                A(offset(self.v, l.start)),
                A(self.matrix[0]),
                U(size),
                U(l.weights()),
                A(self.rate),
                A(self.next),
                F(scale),
                U(inner.into()),
                A(w.state),
            ],
        )?;
        if inner {
            self.orthogonalize(p, w, l)?;
        }
        Ok(())
    }

    fn orthogonalize(&self, p: &mut Plan<'_>, w: &Weights, l: Layer) -> Result<()> {
        let [x, a, b, c] = self.matrix;
        let (r, s) = (l.inputs, l.outputs);
        let size = r * s;
        let m = r.min(s);
        let square = m * m;
        let mult = 0.1 * (r.max(s) as f32).sqrt();
        let op = |p: &mut Plan<'_>, phase, n, x, y, z| {
            p.map(
                "fit_polynomial",
                n,
                vec![
                    A(x),
                    A(y),
                    A(z),
                    U(n),
                    U(phase),
                    A(self.rate),
                    F(mult),
                    A(w.state),
                ],
            )
        };
        let mat = |addr, r, c| Matrix::new(addr, r, c).stored(Storage::Float);
        p.grid(
            "fit_sum",
            [TILES, 1, 1],
            vec![A(x), A(x), A(self.partial), U(0), U(size)],
        )?;
        p.grid(
            "fit_frobenius",
            [1, 1, 1],
            vec![A(self.partial), U(TILES), A(a)],
        )?;
        op(p, 0, size, x, a, x)?;
        for _ in 0..5 {
            let t = mat(x, r, s);
            let short = if r < s { t } else { t.transpose() };
            p.product(short, short.transpose(), mat(a, m, m));
            p.product(mat(a, m, m), mat(a, m, m), mat(b, m, m));
            op(p, 1, square, a, b, b)?;
            if r < s {
                p.product(mat(b, m, m), t, mat(c, r, s));
            } else {
                p.product(t, mat(b, m, m), mat(c, r, s));
            }
            op(p, 2, size, x, c, x)?;
        }
        let params = offset(w.values, l.start);
        op(p, 3, size, params, x, params)
    }
}
