use rumoca_ir_solve::{
    SolveBinaryOperator as Bin, SolveCompareOperator as Cmp, SolveRealFormat, SolveScalarType,
    SolveUnaryOperator as Unary,
};

use serde::Serialize;

use super::super::expression::{Cell, Expressions, HostArithmetic, Value};

pub(super) const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};
pub(super) const ROW_LANES: usize = 4;
const MINIMUM_DIAGONAL: f64 = 1e-15;

#[derive(Clone, Debug, PartialEq, Eq)]
struct Frame {
    matrix: Value,
    work: Value,
    rank: Cell,
}

#[derive(Clone, Copy)]
struct Rotation {
    cosine: Cell,
    inverse_cosine: Cell,
    sine: Cell,
    signed_sine: Cell,
}

struct Pivot {
    accepted: Cell,
    diagonal: Cell,
    rotation: Rotation,
}

#[derive(Debug, Serialize)]
pub(super) struct RankArithmetic {
    active: HostArithmetic,
    pivot: HostArithmetic,
    row: HostArithmetic,
}

impl RankArithmetic {
    pub(super) fn prepare() -> Option<Self> {
        let mut e = Expressions::new(256);
        let diagonal = e.input(0, 0);
        let vector = e.input(0, 1);
        let sign = e.input(0, 2);
        let active = active(&mut e, diagonal)?;
        let step = pivot(&mut e, diagonal, vector, sign)?;
        let rotation = Rotation {
            cosine: e.input(1, 0),
            inverse_cosine: e.input(1, 1),
            sine: e.input(1, 2),
            signed_sine: e.input(1, 3),
        };
        let (factor, work) = rotate(&mut e, diagonal, vector, rotation)?;
        Some(Self {
            active: HostArithmetic::of(&e, &[active])?,
            pivot: HostArithmetic::of(
                &e,
                &[
                    step.accepted,
                    step.diagonal,
                    step.rotation.cosine,
                    step.rotation.inverse_cosine,
                    step.rotation.sine,
                    step.rotation.signed_sine,
                ],
            )?,
            row: HostArithmetic::of(&e, &[factor, work])?,
        })
    }
}

impl Frame {
    fn pivot(
        &mut self,
        e: &mut Expressions,
        rank_type: SolveScalarType,
        column: usize,
        add: bool,
    ) -> Option<Rotation> {
        let n = self.work.len();
        let at = column * n + column;
        let sign = e.boolean(add);
        let step = pivot(e, self.matrix[at], self.work[column], sign)?;
        let rank_one = e.integer(1);
        let deficient = e.binary(rank_type, Bin::Subtract, self.rank, rank_one)?;
        self.rank = e.select(step.accepted, self.rank, deficient)?;
        self.matrix[at] = step.diagonal;
        Some(step.rotation)
    }

    fn row(&mut self, e: &mut Expressions, row: usize, column: usize, r: Rotation) -> Option<()> {
        let at = row * self.work.len() + column;
        (self.matrix[at], self.work[row]) = rotate(e, self.matrix[at], self.work[row], r)?;
        Some(())
    }

    fn active(&self, e: &mut Expressions, column: usize) -> Option<Cell> {
        active(e, self.work[column])
    }

    fn column(
        &mut self,
        e: &mut Expressions,
        ty: SolveScalarType,
        column: usize,
        add: bool,
    ) -> Option<()> {
        let rotation = self.pivot(e, ty, column, add)?;
        for row in column + 1..self.work.len() {
            self.row(e, row, column, rotation)?;
        }
        Some(())
    }
}

fn active(e: &mut Expressions, vector: Cell) -> Option<Cell> {
    let zero = e.real(0);
    e.compare(REAL, Cmp::NotEqual, vector, zero)
}

fn pivot(e: &mut Expressions, old: Cell, vector: Cell, sign: Cell) -> Option<Pivot> {
    let signed_vector = signed(e, vector, sign)?;
    let xx = e.real_binary(Bin::Multiply, signed_vector, vector)?;
    let ll = e.real_binary(Bin::Multiply, old, old)?;
    let pivot = e.real_binary(Bin::Add, ll, xx)?;
    let floor = e.real(MINIMUM_DIAGONAL.to_bits());
    let accepted = e.compare(REAL, Cmp::GreaterEqual, pivot, floor)?;
    let edge = e.select(accepted, pivot, floor)?;
    let diagonal = e.sqrt(edge);
    let cosine = e.real_binary(Bin::Divide, diagonal, old)?;
    let unit = e.real(1f64.to_bits());
    let inverse_cosine = e.real_binary(Bin::Divide, unit, cosine)?;
    let sine = e.real_binary(Bin::Divide, vector, old)?;
    let signed_sine = signed(e, sine, sign)?;
    Some(Pivot {
        accepted,
        diagonal,
        rotation: Rotation {
            cosine,
            inverse_cosine,
            sine,
            signed_sine,
        },
    })
}

fn rotate(e: &mut Expressions, factor: Cell, vector: Cell, r: Rotation) -> Option<(Cell, Cell)> {
    let scaled = e.real_binary(Bin::Multiply, r.signed_sine, vector)?;
    let sum = e.real_binary(Bin::Add, factor, scaled)?;
    let cell = e.real_binary(Bin::Multiply, sum, r.inverse_cosine)?;
    let rotated = e.real_binary(Bin::Multiply, r.cosine, vector)?;
    let cross = e.real_binary(Bin::Multiply, r.sine, cell)?;
    let work = e.real_binary(Bin::Subtract, rotated, cross)?;
    Some((cell, work))
}

fn signed(e: &mut Expressions, value: Cell, sign: Cell) -> Option<Cell> {
    let negative = e.unary(REAL, Unary::Negate, value)?;
    e.select(sign, value, negative)
}

fn counted(
    e: &mut Expressions,
    mut frame: Frame,
    ty: SolveScalarType,
    column: usize,
    add: bool,
    taken: [bool; 2],
) -> Option<(Frame, [Cell; 2])> {
    let mut tests = [0; 2];
    for (offset, &active) in taken.iter().enumerate() {
        let col = column + offset;
        tests[offset] = frame.active(e, col)?;
        if active {
            frame.column(e, ty, col, add)?;
        }
    }
    Some((frame, tests))
}

fn paired(
    e: &mut Expressions,
    mut frame: Frame,
    ty: SolveScalarType,
    column: usize,
    add: bool,
    taken: [bool; 2],
) -> Option<(Frame, [Cell; 2])> {
    let next = column + 1;
    let first = frame.active(e, column)?;
    let r0 = if taken[0] {
        let rotation = frame.pivot(e, ty, column, add)?;
        frame.row(e, next, column, rotation)?;
        Some(rotation)
    } else {
        None
    };
    let second = frame.active(e, next)?;
    let r1 = if taken[1] {
        Some(frame.pivot(e, ty, next, add)?)
    } else {
        None
    };
    let rows = frame.work.len();
    let mut start = next + 1;
    while start + ROW_LANES <= rows {
        if let Some(rotation) = r0 {
            for row in start..start + ROW_LANES {
                frame.row(e, row, column, rotation)?;
            }
        }
        if let Some(rotation) = r1 {
            for row in start..start + ROW_LANES {
                frame.row(e, row, next, rotation)?;
            }
        }
        start += ROW_LANES;
    }
    for row in start..rows {
        if let Some(rotation) = r0 {
            frame.row(e, row, column, rotation)?;
        }
        if let Some(rotation) = r1 {
            frame.row(e, row, next, rotation)?;
        }
    }
    Some((frame, [first, second]))
}

pub(super) fn sequential(
    e: &mut Expressions,
    matrix: Value,
    work: Value,
    ty: SolveScalarType,
    add: bool,
) -> Option<(Value, Cell)> {
    let n = work.len();
    let mut frame = Frame {
        matrix,
        work,
        rank: e.integer(n.try_into().ok()?),
    };
    for column in 0..n {
        let test = frame.active(e, column)?;
        let mut next = frame.clone();
        next.column(e, ty, column, add)?;
        frame.matrix = e.select_value(test, next.matrix, frame.matrix)?;
        frame.work = e.select_value(test, next.work, frame.work)?;
        frame.rank = e.select(test, next.rank, frame.rank)?;
    }
    Some((frame.matrix, frame.rank))
}

/// Compare both column guards and the complete outgoing state at each
/// possible panel position. An inactive first column advances one position.
/// The final unpaired column uses the ordinary recurrence.
pub(super) fn verify(rows: usize, ty: SolveScalarType, add: bool) -> Option<()> {
    let mut e = Expressions::new(12_000_000);
    e.keep_arithmetic_guards();
    let matrix = e.real_inputs(0, rows * rows);
    let work = e.real_inputs(1, rows);
    for column in 0..rows.checked_sub(1)? {
        for rank in rows - column..=rows {
            let frame = Frame {
                matrix: matrix.clone(),
                work: work.clone(),
                rank: e.integer(rank as i64),
            };
            for taken in [[false, false], [false, true], [true, false], [true, true]] {
                let source = counted(&mut e, frame.clone(), ty, column, add, taken)?;
                let target = paired(&mut e, frame.clone(), ty, column, add, taken)?;
                (source == target).then_some(())?;
            }
        }
    }
    Some(())
}
