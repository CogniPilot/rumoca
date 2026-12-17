//! Verify a four-row blocked solve against the exact typed callable.

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolvePureCallOwnerId,
    SolvePureCallTable, SolveRealFormat, SolveScalarType,
};
use serde::Serialize;

use super::expression::{Cell, Expressions, Value};
use super::trace::MAX_TRACE_CELLS;
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result};

/// The extent of an approved Binary64 dense Cholesky solve.
#[derive(Debug, Serialize)]
pub struct BlockedCholeskySolve {
    rows: usize,
}

impl BlockedCholeskySolve {
    pub fn prove(table: &SolvePureCallTable, owner: SolvePureCallOwnerId) -> Result<Self, Refusal> {
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let [lower, rhs] = definition.inputs() else {
            return Err(Refusal::Interface);
        };
        let [rows] = rhs.dimensions() else {
            return Err(Refusal::Interface);
        };
        let real = SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
        };
        let cells = lower.scalar_count() as usize;
        if *rows == 0
            || lower.dimensions() != [*rows, *rows]
            || lower.element_type() != real
            || rhs.element_type() != real
            || cells > MAX_TRACE_CELLS
            || !definition
                .outputs()
                .first()
                .is_some_and(|output| output.value_type() == rhs)
            || !definition.body().assigned_state_types().is_empty()
            || definition.body().runtime_tensor_count() != 0
        {
            return Err(Refusal::Interface);
        }
        let rows = *rows as usize;
        let mut trace = Trace::new(table, 500_000);
        let matrix = trace.expressions.real_inputs(0, cells);
        let rhs = trace.expressions.real_inputs(1, rows);
        let expected =
            solve_blocks(&matrix, rhs.clone(), &mut trace.expressions).ok_or(Refusal::Result)?;
        let actual = trace
            .owner(owner, vec![matrix, rhs], Vec::new())
            .ok_or(Refusal::Trace {
                operation: trace.first_refusal,
            })?;
        if !checked_result(
            definition.outputs(),
            &actual.values,
            &expected,
            &trace.expressions,
        ) {
            return Err(Refusal::Result);
        }
        Ok(Self { rows })
    }
}

fn solve_blocks(matrix: &[Cell], mut values: Value, arithmetic: &mut Expressions) -> Option<Value> {
    let n = values.len();
    let one = arithmetic.real(1_f64.to_bits());
    let inverse = (0..n)
        .map(|row| arithmetic.real_binary(Binary::Divide, one, matrix[row * n + row]))
        .collect::<Option<Value>>()?;
    for first in (0..n).step_by(4) {
        for row in first..(first + 4).min(n) {
            let coefficients = &matrix[row * n..][..n];
            let mut value = values[row];
            if first > 0 {
                let dot = grouped_prefix(arithmetic, &coefficients[..first], &values[..first])?;
                value = arithmetic.real_binary(Binary::Subtract, value, dot)?;
            }
            for column in first..row {
                value = subtract_product(arithmetic, value, coefficients[column], values[column])?;
            }
            values[row] = arithmetic.real_binary(Binary::Multiply, value, inverse[row])?;
        }
    }
    for first in (0..n).step_by(4).rev() {
        solve_backward_block(matrix, &mut values, &inverse, first, arithmetic)?;
    }
    Some(values)
}

fn grouped_prefix(
    arithmetic: &mut Expressions,
    coefficients: &[Cell],
    values: &[Cell],
) -> Option<Cell> {
    let mut lanes = [arithmetic.real(0); 4];
    for (column, (&coefficient, &value)) in coefficients.iter().zip(values).enumerate() {
        let product = arithmetic.real_binary(Binary::Multiply, coefficient, value)?;
        let lane = &mut lanes[column % 4];
        *lane = arithmetic.real_binary(Binary::Add, *lane, product)?;
    }
    let left = arithmetic.real_binary(Binary::Add, lanes[0], lanes[2])?;
    let right = arithmetic.real_binary(Binary::Add, lanes[1], lanes[3])?;
    arithmetic.real_binary(Binary::Add, left, right)
}

fn solve_backward_block(
    matrix: &[Cell],
    values: &mut Value,
    inverse: &Value,
    first: usize,
    arithmetic: &mut Expressions,
) -> Option<()> {
    let n = values.len();
    let last = (first + 4).min(n);
    let zero = arithmetic.real(0);
    let yes = arithmetic.boolean(true);
    let mut nonzero = arithmetic.boolean(false);
    for row in (first..last).rev() {
        let mut value = values[row];
        for later in (row + 1..last).rev() {
            value = subtract_product(arithmetic, value, matrix[later * n + row], values[later])?;
        }
        values[row] = arithmetic.real_binary(Binary::Multiply, value, inverse[row])?;
        let observed = arithmetic.compare(
            SolveScalarType::Real {
                format: SolveRealFormat::Binary64,
            },
            Compare::NotEqual,
            values[row],
            zero,
        )?;
        nonzero = arithmetic.select(nonzero, yes, observed)?;
    }
    for column in 0..first {
        let mut value = values[column];
        if last - first == 4 {
            let [a, b, c, d] = [
                arithmetic.real_binary(
                    Binary::Multiply,
                    matrix[(first + 3) * n + column],
                    values[first + 3],
                )?,
                arithmetic.real_binary(
                    Binary::Multiply,
                    matrix[(first + 2) * n + column],
                    values[first + 2],
                )?,
                arithmetic.real_binary(
                    Binary::Multiply,
                    matrix[(first + 1) * n + column],
                    values[first + 1],
                )?,
                arithmetic.real_binary(
                    Binary::Multiply,
                    matrix[first * n + column],
                    values[first],
                )?,
            ];
            let upper = arithmetic.real_binary(Binary::Add, a, b)?;
            let lower = arithmetic.real_binary(Binary::Add, c, d)?;
            let sum = arithmetic.real_binary(Binary::Add, upper, lower)?;
            value = arithmetic.real_binary(Binary::Subtract, value, sum)?;
        } else {
            for row in (first..last).rev() {
                value = subtract_product(arithmetic, value, matrix[row * n + column], values[row])?;
            }
        }
        values[column] = arithmetic.select(nonzero, value, values[column])?;
    }
    Some(())
}

fn subtract_product(
    arithmetic: &mut Expressions,
    value: Cell,
    coefficient: Cell,
    solved: Cell,
) -> Option<Cell> {
    let delta = arithmetic.real_binary(Binary::Multiply, coefficient, solved)?;
    arithmetic.real_binary(Binary::Subtract, value, delta)
}
