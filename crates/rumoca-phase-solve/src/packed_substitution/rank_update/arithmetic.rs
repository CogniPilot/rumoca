use rumoca_ir_solve::{
    SolveBinaryOperator as Bin, SolveCompareOperator as Cmp, SolveRealFormat, SolveScalarType,
    SolveUnaryOperator as Unary,
};

use super::super::expression::{Cell, Expressions, Value};

pub(super) const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};
pub(super) const ROW_LANES: usize = 4;
pub(super) const MINIMUM_DIAGONAL: f64 = 1e-15;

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
        let vector = self.work[column];
        let diagonal = self.matrix[at];
        let signed_vector = signed(e, vector, add)?;
        let xx = e.real_binary(Bin::Multiply, signed_vector, vector)?;
        let ll = e.real_binary(Bin::Multiply, diagonal, diagonal)?;
        let pivot = e.real_binary(Bin::Add, ll, xx)?;
        let floor = e.real(MINIMUM_DIAGONAL.to_bits());
        let accept = e.compare(REAL, Cmp::GreaterEqual, pivot, floor)?;
        let rank_one = e.integer(1);
        let deficient = e.binary(rank_type, Bin::Subtract, self.rank, rank_one)?;
        self.rank = e.select(accept, self.rank, deficient)?;
        let edge = e.select(accept, pivot, floor)?;
        let root = e.sqrt(edge);
        let cosine = e.real_binary(Bin::Divide, root, diagonal)?;
        let unit = e.real(1f64.to_bits());
        let inverse_cosine = e.real_binary(Bin::Divide, unit, cosine)?;
        let sine = e.real_binary(Bin::Divide, vector, diagonal)?;
        let signed_sine = signed(e, sine, add)?;
        self.matrix[at] = root;
        Some(Rotation {
            cosine,
            inverse_cosine,
            sine,
            signed_sine,
        })
    }

    fn row(&mut self, e: &mut Expressions, row: usize, column: usize, r: Rotation) -> Option<()> {
        let at = row * self.work.len() + column;
        let vector = self.work[row];
        let scaled = e.real_binary(Bin::Multiply, r.signed_sine, vector)?;
        let sum = e.real_binary(Bin::Add, self.matrix[at], scaled)?;
        let cell = e.real_binary(Bin::Multiply, sum, r.inverse_cosine)?;
        let rotated = e.real_binary(Bin::Multiply, r.cosine, vector)?;
        let cross = e.real_binary(Bin::Multiply, r.sine, cell)?;
        self.matrix[at] = cell;
        self.work[row] = e.real_binary(Bin::Subtract, rotated, cross)?;
        Some(())
    }

    fn active(&self, e: &mut Expressions, column: usize) -> Option<Cell> {
        let zero = e.real(0);
        e.compare(REAL, Cmp::NotEqual, self.work[column], zero)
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

fn signed(e: &mut Expressions, value: Cell, add: bool) -> Option<Cell> {
    if add {
        Some(value)
    } else {
        e.unary(REAL, Unary::Negate, value)
    }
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
