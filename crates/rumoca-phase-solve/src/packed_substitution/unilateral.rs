//! Check a no-friction line-search prefix on its bounded Integer interval.

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolvePureCallOutputKind,
    SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat, SolveScalarType,
};
use serde::Serialize;

use super::expression::{Cell, Expressions, Value};
use super::{PackedSubstitutionRefusal as Refusal, Trace};

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};

/// Admission for a prefix with zero friction rows and an in-range active interval.
#[derive(Debug, Serialize)]
pub struct GuardedUnilateralPrefix {
    rows: usize,
}

impl GuardedUnilateralPrefix {
    pub fn prove(table: &SolvePureCallTable, owner: SolvePureCallOwnerId) -> Result<Self, Refusal> {
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let [
            alpha,
            start,
            velocity,
            weights,
            resistance,
            loss,
            smooth,
            equality,
            friction,
            end,
        ] = definition.inputs()
        else {
            return Err(Refusal::Interface);
        };
        let [rows] = start.dimensions() else {
            return Err(Refusal::Interface);
        };
        let [totals, remaining] = definition.outputs() else {
            return Err(Refusal::Interface);
        };
        if !(1..=8).contains(rows)
            || alpha.element_type() != REAL
            || !alpha.dimensions().is_empty()
            || [start, velocity, weights, resistance, loss]
                .iter()
                .any(|ty| *ty != start)
            || start.element_type() != REAL
            || smooth.element_type() != REAL
            || smooth.dimensions() != [2]
            || [equality, friction, end].iter().any(|ty| {
                !ty.dimensions().is_empty()
                    || !matches!(ty.element_type(), SolveScalarType::Integer(_))
            })
            || totals.kind() != SolvePureCallOutputKind::Result
            || totals.value_type().element_type() != REAL
            || totals.value_type().dimensions() != [3]
            || remaining.kind() != SolvePureCallOutputKind::Result
            || remaining.value_type() != smooth
            || !definition.body().assigned_state_types().is_empty()
            || definition.body().runtime_tensor_count() != 0
        {
            return Err(Refusal::Interface);
        }
        let rows = *rows as usize;
        let lengths = [1, rows, rows, rows, rows, rows, 2];
        for first in 0..=rows {
            for limit in first..=rows {
                verify_entry(table, owner, lengths, first, limit)?;
            }
        }
        Ok(Self { rows })
    }
}

fn verify_entry(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    lengths: [usize; 7],
    first: usize,
    limit: usize,
) -> Result<(), Refusal> {
    let mut trace = Trace::new(table, 70_000);
    let mut input: Vec<Value> = lengths
        .into_iter()
        .enumerate()
        .map(|(index, count)| trace.expressions.real_inputs(index, count))
        .collect();
    let expected = Prefix::new(&mut trace.expressions, &input)
        .and_then(|mut prefix| prefix.run(first, limit))
        .ok_or(Refusal::Result)?;
    for value in [first, 0, limit] {
        input.push(vec![trace.expressions.integer(value as i64)]);
    }
    let result = trace
        .owner(owner, input, Vec::new())
        .ok_or(Refusal::Trace {
            operation: trace.first_refusal,
        })?;
    (result.values == expected)
        .then_some(())
        .ok_or(Refusal::Result)
}

struct Prefix<'a> {
    arithmetic: &'a mut Expressions,
    alpha: Cell,
    rows: [&'a [Cell]; 3],
    smooth: [Cell; 2],
    zero: Cell,
    half: Cell,
}

impl<'a> Prefix<'a> {
    fn new(arithmetic: &'a mut Expressions, input: &'a [Value]) -> Option<Self> {
        let [alpha, start, velocity, weight, _, _, smooth] = input else {
            return None;
        };
        let zero = arithmetic.real(0);
        let half = arithmetic.real(0.5_f64.to_bits());
        Some(Self {
            arithmetic,
            alpha: *alpha.first()?,
            rows: [start, velocity, weight],
            smooth: smooth.as_slice().try_into().ok()?,
            zero,
            half,
        })
    }

    fn run(&mut self, first: usize, limit: usize) -> Option<Vec<Value>> {
        let prefix = first + (limit - first) / 4 * 4;
        let mut totals = if first < prefix {
            self.groups(first, prefix)?
        } else {
            [self.zero; 3]
        };
        for row in prefix..limit {
            let terms = self.scalar(row)?;
            for (total, term) in totals.iter_mut().zip(terms) {
                *total = self.add(*total, term)?;
            }
        }
        Some(vec![totals.to_vec(), self.smooth.to_vec()])
    }

    fn groups(&mut self, first: usize, limit: usize) -> Option<[Cell; 3]> {
        let [linear, quadratic] = self.smooth;
        let quarter = self.arithmetic.real(0.25_f64.to_bits());
        let two = self.arithmetic.real(2.0_f64.to_bits());
        let doubled_alpha = self.mul(two, self.alpha)?;
        let derivative = self.mul(doubled_alpha, quadratic)?;
        let derivative = self.add(derivative, linear)?;
        let derivative = self.mul(quarter, derivative)?;
        let mut lanes = [[self.zero, derivative, self.zero]; 4];
        for row in first..limit {
            let terms = self.vector(row)?;
            for (total, term) in lanes[(row - first) % 4].iter_mut().zip(terms) {
                *total = self.add(*total, term)?;
            }
        }
        let cost = self.lane_sum(&lanes, 0)?;
        let slope = self.lane_sum(&lanes, 1)?;
        let curvature = self.lane_sum(&lanes, 2)?;
        let delta = self.mul(self.alpha, quadratic)?;
        let delta = self.add(delta, linear)?;
        let delta = self.mul(self.alpha, delta)?;
        let cost = self.add(cost, delta)?;
        let smooth_curvature = self.mul(two, quadratic)?;
        let curvature = self.add(curvature, smooth_curvature)?;
        self.smooth = [self.zero; 2];
        Some([
            self.add(self.zero, cost)?,
            self.add(self.zero, slope)?,
            self.add(self.zero, curvature)?,
        ])
    }

    fn lane_sum(&mut self, lanes: &[[Cell; 3]; 4], term: usize) -> Option<Cell> {
        let left = self.add(lanes[0][term], lanes[2][term])?;
        let right = self.add(lanes[1][term], lanes[3][term])?;
        self.add(left, right)
    }

    fn row(&mut self, row: usize) -> Option<[Cell; 5]> {
        let [start, velocity, weight] = self.rows.map(|source| source[row]);
        let step = self.mul(self.alpha, velocity)?;
        let x = self.add(start, step)?;
        Some([start, velocity, weight, step, x])
    }

    fn vector(&mut self, row: usize) -> Option<[Cell; 3]> {
        let [start, velocity, weight, step, x] = self.row(row)?;
        let initial = self.active(start)?;
        let active = self.active(x)?;
        let product = self.mul(weight, velocity)?;
        let slope = self.mul(x, product)?;
        let curvature = self.mul(velocity, product)?;
        let slope = self.select(active, slope, self.zero)?;
        let curvature = self.select(active, curvature, self.zero)?;
        let forward = self.select(initial, step, x)?;
        let reverse = self
            .arithmetic
            .real_binary(Binary::Subtract, self.zero, start)?;
        let a = self.select(active, forward, reverse)?;
        let movement = self.add(start, x)?;
        let correction = self.select(initial, movement, x)?;
        let b = self.select(active, correction, start)?;
        let product = self.mul(a, b)?;
        let cost = self.mul(weight, product)?;
        let cost = self.mul(self.half, cost)?;
        let any = self
            .arithmetic
            .binary(SolveScalarType::Boolean, Binary::Or, active, initial)?;
        Some([self.select(any, cost, self.zero)?, slope, curvature])
    }

    fn scalar(&mut self, row: usize) -> Option<[Cell; 3]> {
        let [start, velocity, weight, step, x] = self.row(row)?;
        let initial = self.active(start)?;
        let active = self.active(x)?;
        let weighted = self.mul(weight, velocity)?;
        let slope = self.mul(x, weighted)?;
        let curvature = self.mul(velocity, weighted)?;
        let half = self.mul(self.half, weight)?;
        let movement = self.add(start, x)?;
        let both_active = self.mul(half, step)?;
        let both_active = self.mul(both_active, movement)?;
        let entered = self.mul(half, x)?;
        let entered = self.mul(entered, x)?;
        let active_cost = self.select(initial, both_active, entered)?;

        let leaving = self.mul(half, start)?;
        let leaving = self.mul(leaving, start)?;
        let leaving =
            self.arithmetic
                .unary(REAL, rumoca_ir_solve::SolveUnaryOperator::Negate, leaving)?;
        let inactive_cost = self.select(initial, leaving, self.zero)?;
        Some([
            self.select(active, active_cost, inactive_cost)?,
            self.select(active, slope, self.zero)?,
            self.select(active, curvature, self.zero)?,
        ])
    }

    fn select(&mut self, test: Cell, yes: Cell, no: Cell) -> Option<Cell> {
        self.arithmetic.select(test, yes, no)
    }

    fn active(&mut self, residual: Cell) -> Option<Cell> {
        self.arithmetic
            .compare(REAL, Compare::Less, residual, self.zero)
    }

    fn add(&mut self, lhs: Cell, rhs: Cell) -> Option<Cell> {
        self.arithmetic.real_binary(Binary::Add, lhs, rhs)
    }

    fn mul(&mut self, lhs: Cell, rhs: Cell) -> Option<Cell> {
        self.arithmetic.real_binary(Binary::Multiply, lhs, rhs)
    }
}
