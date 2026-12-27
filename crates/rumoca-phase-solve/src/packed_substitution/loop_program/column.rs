// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A candidate order for a dense factor and solve. Each column can project
//! the right hand side and all lower rows simultaneously. Its trace must
//! agree with every cell of the original two results, including the upper
//! triangle and the reduction order used by the triangular substitution.

use rumoca_ir_solve::{SolveBinaryOperator as B, SolveRealFormat};

#[cfg(test)]
mod tests;

use super::{Buffer, Index, LoopProgram, Real, Step, independent_range, range};
use Index::{Literal as N, Local as I};
use Real::Local as R;

impl LoopProgram {
    /// Per-buffer offsets and total number of Binary32 values in one tile.
    /// Column programs contain only ordered sweeps, independent ranges, and
    /// ordered prefixes whose live values reach a parallel suffix via buffers.
    /// The checked passes never communicate through a lane's private locals.
    pub fn cooperative_sweep(&self) -> Option<(Vec<usize>, usize)> {
        if self.symbol_hint != "column_solve" || self.real_format != SolveRealFormat::Binary32 {
            return None;
        }
        let mut total = 0usize;
        let mut offsets = Vec::new();
        for buffer in &self.buffers {
            offsets.push(total);
            total = total.checked_add(buffer.length)?;
        }
        Some((offsets, total))
    }
}

fn matrix(row: Index, col: Index, n: usize) -> Index {
    Index::Multiply(Box::new(row), n).add(col)
}

fn bind(name: &'static str, value: Real) -> Step {
    Step::LetReal { name, value }
}

fn scaled(x: Real, y: Real) -> Real {
    x.binary(B::Multiply, y)
}

fn subtract_dot(n: usize, row: Index, col: Index, acc: &'static str) -> Step {
    let left = matrix(row, I("k"), n).read("lower");
    let right = matrix(col.clone(), I("k"), n).read("lower");
    range(
        "k",
        N(0),
        col,
        false,
        1,
        vec![Step::SetReal {
            name: acc,
            value: left.negate().fma32(right, R(acc)),
        }],
    )
}

fn pivot(n: usize) -> Vec<Step> {
    let j = I("j");
    let d = matrix(j.clone(), j.clone(), n);
    let corrected = scaled(scaled(Real::Literal(0.5), R("diagonal")), R("scale"))
        .negate()
        .fma32(R("scale"), Real::Literal(1.5));
    vec![
        bind("sum", d.clone().read("lower")),
        subtract_dot(n, j.clone(), j.clone(), "sum"),
        bind("diagonal", Real::Literal(1e-30).binary(B::Max, R("sum"))),
        bind("scale", Real::ReciprocalSqrt32(Box::new(R("diagonal")))),
        j.clone().store("inverse", scaled(R("scale"), corrected)),
        d.store("lower", scaled(R("diagonal"), j.clone().read("inverse"))),
        j.clone().store(
            "solution",
            scaled(j.clone().read("inverse"), j.read("solution")),
        ),
    ]
}

fn column(n: usize) -> Step {
    let j = I("j");
    let i = I("i");
    let ij = matrix(i.clone(), j.clone(), n);
    independent_range(
        "row",
        N(n).minus(j.clone().plus(1)),
        vec![
            Step::LetIndex {
                name: "i",
                value: j.clone().plus(1).add(I("row")),
            },
            bind("dot", ij.clone().read("lower")),
            subtract_dot(n, i.clone(), j.clone(), "dot"),
            bind("entry", scaled(R("dot"), j.clone().read("inverse"))),
            ij.store("lower", R("entry")),
            i.clone().store(
                "solution",
                R("entry")
                    .negate()
                    .fma32(j.read("solution"), i.read("solution")),
            ),
        ],
    )
}

fn update(n: usize, source: Index, target: Index) -> Step {
    let a = matrix(source.clone(), target.clone(), n).read("lower");
    target.clone().store(
        "solution",
        a.negate()
            .fma32(source.read("solution"), target.read("solution")),
    )
}

fn scale_row() -> Step {
    let j = I("j");
    j.clone().store(
        "solution",
        scaled(j.clone().read("solution"), j.read("inverse")),
    )
}

fn back_substitution(n: usize, split: usize) -> Vec<Step> {
    let j = I("j");
    let i = I("i");
    let mut steps = Vec::new();
    if split < n {
        // The short tail is accumulated in increasing column order.
        steps.push(range(
            "j",
            N(split),
            N(n),
            true,
            1,
            vec![
                range(
                    "i",
                    j.clone().plus(1),
                    N(n),
                    false,
                    1,
                    vec![update(n, i.clone(), j.clone())],
                ),
                scale_row(),
            ],
        ));
        steps.push(independent_range(
            "i",
            N(split),
            vec![range(
                "j",
                N(split),
                N(n),
                false,
                1,
                vec![update(n, j.clone(), i.clone())],
            )],
        ));
    }
    steps.push(range(
        "j",
        N(0),
        N(split),
        true,
        1,
        vec![
            scale_row(),
            independent_range("i", j.clone(), vec![update(n, j, i)]),
        ],
    ));
    steps
}

pub(in crate::packed_substitution) fn factor_and_solve(n: usize, split: usize) -> LoopProgram {
    let mut pass = pivot(n);
    pass.push(column(n));
    let mut body = vec![range("j", N(0), N(n), false, 1, pass)];
    body.extend(back_substitution(n, split));
    LoopProgram {
        symbol_hint: "column_solve",
        real_format: SolveRealFormat::Binary32,
        direct_result: true,
        tables: vec![],
        buffers: vec![
            Buffer {
                name: "solution",
                length: n,
                input: Some(1),
                output: Some(0),
            },
            Buffer {
                name: "lower",
                length: n * n,
                input: Some(0),
                output: Some(1),
            },
            Buffer {
                name: "inverse",
                length: n,
                input: None,
                output: None,
            },
        ],
        body,
        status_output: None,
        tile: vec![],
    }
    .in_format(SolveRealFormat::Binary32)
}
