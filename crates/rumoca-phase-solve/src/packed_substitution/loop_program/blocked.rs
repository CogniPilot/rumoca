//! Ordered dense triangular sweeps, including the partial block.

use std::num::NonZeroUsize;

use rumoca_ir_solve::{SolveBinaryOperator as B, SolveCompareOperator as C};

use super::{Buffer, Index, LoopProgram, Predicate, Real, Step, independent_range, range};

const FULL_BLOCK: NonZeroUsize = NonZeroUsize::MIN.saturating_add(3);
const WIDTH: usize = FULL_BLOCK.get();
const FIRST: Index = Index::Local("first");
const COLUMN: Index = Index::Local("column");

pub(in crate::packed_substitution) fn solve_blocked(rows: usize) -> LoopProgram {
    let tail = rows % WIDTH;
    let full = rows - tail;
    let start = Index::Literal(0);
    let end = Index::Literal(full);
    let mut body = vec![range(
        "first",
        start.clone(),
        end.clone(),
        false,
        WIDTH,
        forward(rows, WIDTH),
    )];
    if let Some(tail) = NonZeroUsize::new(tail) {
        let mut partial = vec![Step::LetIndex {
            name: "first",
            value: end.clone(),
        }];
        partial.extend(forward(rows, tail.get()));
        partial.extend(backward(rows, tail));
        body.push(Step::Scope { body: partial });
    }
    body.push(range(
        "first",
        start,
        end,
        true,
        WIDTH,
        backward(rows, FULL_BLOCK),
    ));
    LoopProgram {
        symbol_hint: "blocked_solve",
        real_format: rumoca_ir_solve::SolveRealFormat::Binary64,
        direct_result: false,
        tables: Vec::new(),
        buffers: vec![
            Buffer {
                name: "lower",
                length: rows * rows,
                input: Some(0),
                output: None,
            },
            Buffer {
                name: "x",
                length: rows,
                input: Some(1),
                output: Some(0),
            },
            Buffer {
                name: "inverse",
                length: rows,
                input: None,
                output: None,
            },
            Buffer {
                name: "sums",
                length: WIDTH * WIDTH,
                input: None,
                output: None,
            },
        ],
        body,
        status_output: None,
        tile: Vec::new(),
    }
}

fn coefficient(rows: usize, row: usize, col: Index) -> Real {
    Index::Multiply(Box::new(FIRST.plus(row)), rows)
        .add(col)
        .read("lower")
}

fn product(rows: usize, row: usize, col: Index, solved: Real) -> Real {
    coefficient(rows, row, col).binary(B::Multiply, solved)
}

fn forward(rows: usize, width: usize) -> Vec<Step> {
    let mut body = vec![Step::IfIndexLess {
        left: Index::Literal(0),
        right: FIRST,
        body: prefix(rows, width),
        otherwise: Vec::new(),
    }];
    for row in 0..width {
        let at = FIRST.plus(row);
        let inverse = Real::Literal(1.0).binary(B::Divide, coefficient(rows, row, at.clone()));
        body.push(at.clone().store("inverse", inverse));
        let value = (0..row).fold(at.clone().read("x"), |value, col| {
            let previous = FIRST.plus(col);
            value.binary(
                B::Subtract,
                product(rows, row, previous.clone(), previous.read("x")),
            )
        });
        body.push(
            at.clone()
                .store("x", value.binary(B::Multiply, at.read("inverse"))),
        );
    }
    body
}

fn prefix(rows: usize, width: usize) -> Vec<Step> {
    let mut body = (0..width * WIDTH)
        .map(|lane| Index::Literal(lane).store("sums", Real::Literal(0.0)))
        .collect::<Vec<_>>();
    let terms = (0..width).flat_map(|row| {
        (0..WIDTH).map(move |lane| {
            let at = Index::Literal(row * WIDTH + lane);
            let col = COLUMN.plus(lane);
            let term = product(rows, row, col.clone(), col.read("x"));
            at.clone()
                .store("sums", at.read("sums").binary(B::Add, term))
        })
    });
    body.push(range(
        "column",
        Index::Literal(0),
        FIRST,
        false,
        WIDTH,
        terms.collect(),
    ));
    for row in 0..width {
        let [a, b, c, d] =
            std::array::from_fn(|lane| Index::Literal(row * WIDTH + lane).read("sums"));
        let sum = a.binary(B::Add, c).binary(B::Add, b.binary(B::Add, d));
        let at = FIRST.plus(row);
        body.push(at.clone().store("x", at.read("x").binary(B::Subtract, sum)));
    }
    body
}

fn backward(rows: usize, width: NonZeroUsize) -> Vec<Step> {
    let width = width.get();
    let mut body = Vec::new();
    for row in (0..width).rev() {
        let at = FIRST.plus(row);
        let value = ((row + 1)..width)
            .rev()
            .fold(at.clone().read("x"), |value, later| {
                value.binary(
                    B::Subtract,
                    product(rows, later, at.clone(), FIRST.plus(later).read("x")),
                )
            });
        body.push(
            at.clone()
                .store("x", value.binary(B::Multiply, at.read("inverse"))),
        );
    }
    let row_nonzero = |row| {
        FIRST
            .plus(row)
            .read("x")
            .compare(C::NotEqual, Real::Literal(0.0))
    };
    let last = width - 1;
    let nonzero = (0..last).rev().fold(row_nonzero(last), |lhs, row| {
        Predicate::Or(Box::new(lhs), Box::new(row_nonzero(row)))
    });
    body.push(Step::If {
        test: nonzero,
        body: vec![independent_range(
            "column",
            FIRST,
            vec![backward_column(rows, width)],
        )],
    });
    body
}

fn backward_column(rows: usize, width: usize) -> Step {
    let term = |row| product(rows, row, COLUMN, FIRST.plus(row).read("x"));
    let value = COLUMN.read("x");
    let updated = if width == WIDTH {
        let upper = term(3).binary(B::Add, term(2));
        let lower = term(1).binary(B::Add, term(0));
        value.binary(B::Subtract, upper.binary(B::Add, lower))
    } else {
        (0..width)
            .rev()
            .fold(value, |value, row| value.binary(B::Subtract, term(row)))
    };
    COLUMN.store("x", updated)
}
