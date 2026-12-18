//! Check a no-friction line-search prefix on its bounded Integer interval.

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolvePureCallOutputKind,
    SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat, SolveScalarType,
};
use serde::Serialize;

use super::expression::{Cell, Expressions, HostArithmetic, Value};
use super::{PackedSubstitutionRefusal as Refusal, Trace};

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};
const MAX_OFFSET_ROWS: usize = 8;
const MAX_ZERO_START_ROWS: usize = 32;
const LANES: usize = 4;
const REDUCTION_HALVES: [usize; 2] = [0, 1];

/// Admission for a prefix with zero friction rows and an in-range active interval.
#[derive(Debug, Serialize)]
pub struct GuardedUnilateralPrefix {
    rows: usize,
    max_first: usize,
    lanes: usize,
    reduction_halves: [usize; 2],
    slope_seed: HostArithmetic,
    group: HostArithmetic,
    grouped_result: HostArithmetic,
    tail: HostArithmetic,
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
        let rows = *rows as usize;
        if !(1..=MAX_ZERO_START_ROWS).contains(&rows)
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
        let max_first = if rows <= MAX_OFFSET_ROWS { rows } else { 0 };
        let lengths = [1, rows, rows, rows, rows, rows, 2];
        for first in 0..=max_first {
            for limit in first..=rows {
                verify_entry(table, owner, lengths, first, limit)?;
            }
        }
        Self::schedule(rows, max_first).ok_or(Refusal::Result)
    }

    fn schedule(rows: usize, max_first: usize) -> Option<Self> {
        let mut arena = Expressions::new(2_000);
        let inputs: Vec<_> = [1, 1, 1, 1, 1, 1, 2]
            .into_iter()
            .enumerate()
            .map(|(index, count)| arena.real_inputs(index, count))
            .collect();
        let incoming = arena.real_inputs(7, 3).try_into().ok()?;
        let mut prefix = Prefix::new(&mut arena, &inputs)?;
        let slope_seed = prefix.slope_seed()?;
        let group = prefix.vector(0)?;
        let group = prefix.accumulate(incoming, group)?;
        let tail = prefix.scalar(0)?;
        let tail = prefix.accumulate(incoming, tail)?;
        let grouped_result = prefix.finish_groups(incoming)?;
        Some(Self {
            rows,
            max_first,
            lanes: LANES,
            reduction_halves: REDUCTION_HALVES,
            slope_seed: HostArithmetic::of(&arena, &[slope_seed])?,
            group: HostArithmetic::of(&arena, &group)?,
            grouped_result: HostArithmetic::of(&arena, &grouped_result)?,
            tail: HostArithmetic::of(&arena, &tail)?,
        })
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
        let prefix = first + (limit - first) / LANES * LANES;
        let mut totals = if first < prefix {
            self.groups(first, prefix)?
        } else {
            [self.zero; 3]
        };
        for row in prefix..limit {
            let terms = self.scalar(row)?;
            totals = self.accumulate(totals, terms)?;
        }
        Some(vec![totals.to_vec(), self.smooth.to_vec()])
    }

    fn groups(&mut self, first: usize, limit: usize) -> Option<[Cell; 3]> {
        let derivative = self.slope_seed()?;
        let mut lanes = [[self.zero, derivative, self.zero]; LANES];
        for row in first..limit {
            let terms = self.vector(row)?;
            let lane = &mut lanes[(row - first) % LANES];
            *lane = self.accumulate(*lane, terms)?;
        }
        let grouped = [
            self.lane_sum(&lanes, 0)?,
            self.lane_sum(&lanes, 1)?,
            self.lane_sum(&lanes, 2)?,
        ];
        let result = self.finish_groups(grouped)?;
        self.smooth = [self.zero; 2];
        Some(result)
    }

    fn slope_seed(&mut self) -> Option<Cell> {
        let [linear, quadratic] = self.smooth;
        let quarter = self.arithmetic.real(0.25_f64.to_bits());
        let two = self.arithmetic.real(2.0_f64.to_bits());
        let doubled_alpha = self.mul(two, self.alpha)?;
        let derivative = self.mul(doubled_alpha, quadratic)?;
        let derivative = self.add(derivative, linear)?;
        self.mul(quarter, derivative)
    }

    fn finish_groups(&mut self, [cost, slope, curvature]: [Cell; 3]) -> Option<[Cell; 3]> {
        let [linear, quadratic] = self.smooth;
        let two = self.arithmetic.real(2.0_f64.to_bits());
        let delta = self.mul(self.alpha, quadratic)?;
        let delta = self.add(delta, linear)?;
        let delta = self.mul(self.alpha, delta)?;
        let cost = self.add(cost, delta)?;
        let smooth_curvature = self.mul(two, quadratic)?;
        let curvature = self.add(curvature, smooth_curvature)?;
        self.accumulate([self.zero; 3], [cost, slope, curvature])
    }

    fn lane_sum(&mut self, lanes: &[[Cell; 3]; LANES], term: usize) -> Option<Cell> {
        let [a, b] = REDUCTION_HALVES.map(|half| half * (LANES / 2));
        let left = self.add(lanes[a][term], lanes[b][term])?;
        let right = self.add(lanes[a + 1][term], lanes[b + 1][term])?;
        self.add(left, right)
    }

    fn accumulate(&mut self, mut totals: [Cell; 3], terms: [Cell; 3]) -> Option<[Cell; 3]> {
        for (total, term) in totals.iter_mut().zip(terms) {
            *total = self.add(*total, term)?;
        }
        Some(totals)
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
