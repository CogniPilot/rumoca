//! Backward differences on a uniform grid. Rejected trials use separate
//! storage and cannot alter the last accepted polynomial.

use super::equations::{Failure, Trial};
use super::{
    MeIntegrationError, MeNumericalFailure, Settings, accepted_interval_contains, decay::Series,
    kernels, numerical,
};

const WEIGHTS: [[f64; 3]; 5] = [
    kernels::order_1(),
    kernels::order_2(),
    kernels::order_3(),
    kernels::order_4(),
    kernels::order_5(),
];

/// A degree with coefficients supplied by NumericalDifferentiation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Order(usize);

impl Order {
    pub(super) const FIRST: Self = Self(1);
    pub(super) const SECOND: Self = Self(2);

    pub(super) fn index(self) -> usize {
        self.0
    }

    pub(super) fn lower(self) -> Option<Self> {
        (self.0 > 1).then(|| Self(self.0 - 1))
    }

    pub(super) fn higher(self) -> Option<Self> {
        (self.0 < WEIGHTS.len()).then(|| Self(self.0 + 1))
    }

    pub(super) fn alpha(self) -> f64 {
        WEIGHTS[self.0 - 1][1]
    }

    pub(super) fn coefficient(self) -> f64 {
        WEIGHTS[self.0 - 1][2]
    }
}

#[derive(Clone, Copy)]
pub(super) struct Step {
    pub(super) end: f64,
    pub(super) h: f64,
    pub(super) order: Order,
}

/// The initial quadratic has a known left derivative. Later polynomials
/// are determined by the history of accepted states.
enum Update {
    Differences(Order),
    AnchoredQuadratic,
}

/// D[0] is the state. The two differences above the current order are
/// retained for adjacent-order error estimates.
type Row = [f64; WEIGHTS.len() + 3];

#[derive(Clone, Copy)]
enum Extension {
    Differences(Step),
    Series,
}

pub(super) struct History {
    pub(super) time: f64,
    pub(super) regular_steps: usize,
    step_size: f64,
    accepted: Option<Extension>,
    series: Series,
    left: Vec<f64>,
    left_time: f64,
    rows: Vec<Row>,
}

impl History {
    pub(super) fn new(width: usize) -> Self {
        Self {
            time: 0.0,
            regular_steps: 0,
            step_size: 0.0,
            accepted: None,
            series: Series::default(),
            left_time: 0.0,
            left: vec![0.0; width],
            rows: vec![Row::default(); width],
        }
    }

    pub(super) fn restart(&mut self, time: f64, values: &[f64], rates: &[f64], h: f64) {
        self.time = time;
        self.regular_steps = 0;
        self.accepted = None;
        self.step_size = h;
        for ((row, &value), &rate) in self.rows.iter_mut().zip(values).zip(rates) {
            row.fill(0.0);
            row[0] = value;
            row[1] = h * rate;
        }
    }

    pub(super) fn value(&self, index: usize) -> f64 {
        self.rows[index][0]
    }

    #[cfg(test)]
    pub(super) fn has_series(&self) -> bool {
        matches!(self.accepted, Some(Extension::Series))
    }

    pub(super) fn starts_at(&self, time: f64, states: &[f64]) -> bool {
        self.time.to_bits() == time.to_bits()
            && self
                .rows
                .iter()
                .map(|row| row[0])
                .eq(states.iter().copied())
    }

    pub(super) fn prepare(&self, step: Step, trial: &mut Differences) {
        trial.update = Update::Differences(step.order);
        let order = step.order.index();
        let ratio = step.h / self.step_size;
        let transform = (step.h != self.step_size).then(|| regrid(order, ratio));
        for (i, (past, row)) in self.rows.iter().zip(&mut trial.rows).enumerate() {
            *row = *past;
            if let Some(weights) = transform.as_ref() {
                regrid_row(row, past, weights, order);
            }
            (trial.prediction[i], trial.harmonic[i]) = predict(row, order);
        }
    }

    pub(super) fn accept(&mut self, step: Step, trial: &mut Differences) {
        let same = matches!(self.accepted, Some(Extension::Differences(last))
            if last.h == step.h && last.order == step.order);
        self.regular_steps = if same {
            self.regular_steps.saturating_add(1)
        } else {
            1
        };
        self.left_time = self.time;
        for (left, row) in self.left.iter_mut().zip(&self.rows) {
            *left = row[0];
        }
        std::mem::swap(&mut self.rows, &mut trial.rows);
        self.time = step.end;
        self.accepted = Some(Extension::Differences(step));
        self.step_size = step.h;
    }

    /// The polynomial owns interpolation over this interval. The next BDF
    /// trial starts with a new first difference at its right endpoint.
    pub(super) fn accept_series(
        &mut self,
        end: f64,
        values: &[f64],
        rates: &[f64],
        next_h: f64,
        series: &mut Series,
    ) {
        self.left_time = self.time;
        self.restart(end, values, rates, next_h);
        std::mem::swap(&mut self.series, series);
        self.accepted = Some(Extension::Series);
    }

    pub(super) fn estimate(&self, settings: &Settings, order: Order) -> f64 {
        let coefficient = order.coefficient();
        let sum = self
            .rows
            .iter()
            .enumerate()
            .map(|(i, row)| settings.square(i, row[0], coefficient * row[order.index() + 1]))
            .sum();
        settings.norm(sum)
    }

    pub(super) fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        let failure = MeNumericalFailure::Interpolation;
        let extension = self
            .accepted
            .ok_or_else(|| numerical(failure, "no accepted BDF interval"))?;
        if states.len() != self.rows.len()
            || !accepted_interval_contains(self.left_time, self.time, time)
        {
            return Err(numerical(failure, "invalid BDF sample time or state width"));
        }
        let t = time.clamp(self.left_time, self.time);
        let width = self.time - self.left_time;
        let from_left = (t - self.left_time) / width;
        match extension {
            Extension::Differences(step) => {
                let weights = basis(step.order.index(), (t - self.time) / width);
                for ((out, &left), row) in states.iter_mut().zip(&self.left).zip(&self.rows) {
                    *out = interpolate(left, row, &weights, step.order, from_left);
                }
            }
            Extension::Series => self.series.sample(from_left, states),
        }
        if !states.iter().all(|value| value.is_finite()) {
            return Err(numerical(failure, "nonfinite BDF sample"));
        }
        Ok(())
    }
}

pub(super) struct Differences {
    pub(super) prediction: Vec<f64>,
    pub(super) harmonic: Vec<f64>,
    rows: Vec<Row>,
    update: Update,
}

fn predict(row: &Row, order: usize) -> (f64, f64) {
    let mut sums = [0.0; 2];
    for j in (1..=order).rev() {
        sums = kernels::predict([sums[0], sums[1], row[j], WEIGHTS[j - 1][0]]);
    }
    (row[0] + sums[0], sums[1])
}

impl Differences {
    pub(super) fn new(width: usize) -> Self {
        Self {
            prediction: vec![0.0; width],
            harmonic: vec![0.0; width],
            rows: vec![Row::default(); width],
            update: Update::Differences(Order::FIRST),
        }
    }

    /// Use only trial storage. A rejected startup leaves the linear
    /// history, including its exact initial slope, available for retry.
    pub(super) fn prepare_quadratic(
        &mut self,
        h: f64,
        probe: f64,
        origin: &[f64],
        rate: &[f64],
        probe_rate: &[f64],
    ) -> bool {
        self.update = Update::AnchoredQuadratic;
        for (i, row) in self.rows.iter_mut().enumerate() {
            row.fill(0.0);
            row[0] = origin[i];
            [row[1], row[2]] = kernels::starter_differences([h, probe, rate[i], probe_rate[i]]);
            (self.prediction[i], self.harmonic[i]) = predict(row, Order::SECOND.index());
            if !self.prediction[i].is_finite() || !self.harmonic[i].is_finite() {
                return false;
            }
        }
        true
    }

    /// Extend the polynomial to the solved point, then evaluate that same
    /// polynomial and its derivative for the independent ODE defect check.
    pub(super) fn extend(
        &mut self,
        states: &[f64],
        delta: &[f64],
        midpoint: &mut [f64],
        midpoint_rate: &mut [f64],
    ) -> Trial<()> {
        let order = match self.update {
            Update::Differences(order) => order,
            Update::AnchoredQuadratic => Order::SECOND,
        };
        let k = order.index();
        let weights = basis(k, -0.5);
        for (i, row) in self.rows.iter_mut().enumerate() {
            let left = row[0];
            row[k + 2] = delta[i] - row[k + 1];
            row[k + 1] = delta[i];
            for j in (1..=k).rev() {
                row[j] += row[j + 1];
            }
            if let Update::AnchoredQuadratic = self.update {
                [row[2]] = kernels::anchored_curvature([row[2], delta[i]]);
            }
            row[0] = states[i];
            midpoint[i] = interpolate(left, row, &weights, order, 0.5);
            midpoint_rate[i] = (1..=k).map(|j| weights[j][1] * row[j]).sum();
            if !midpoint[i].is_finite() || !midpoint_rate[i].is_finite() {
                return Err(Failure::NonFinite);
            }
        }
        Ok(())
    }
}

type Basis = [[f64; 2]; WEIGHTS.len() + 1];

fn basis(order: usize, theta: f64) -> Basis {
    let mut weights = Basis::default();
    weights[0] = [1.0, 0.0];
    for j in 1..=order {
        let [value, derivative] = weights[j - 1];
        weights[j] = kernels::basis([theta, j as f64, value, derivative]);
    }
    weights
}

fn interpolate(left: f64, row: &Row, weights: &Basis, order: Order, from_left: f64) -> f64 {
    // Shift the constant and linear terms together to the nearer node.
    // Higher Newton basis polynomials vanish at both nodes.
    let mut value = if from_left < 0.5 {
        left + from_left * row[1]
    } else {
        row[0] + weights[1][0] * row[1]
    };
    for j in 2..=order.index() {
        value += weights[j][0] * row[j];
    }
    value
}

/// Evaluate each basis at the new grid's nodes, then difference those
/// values. The constant state never enters a subtractive transformation.
fn regrid(order: usize, ratio: f64) -> [Row; WEIGHTS.len() + 1] {
    let mut matrix = [Row::default(); WEIGHTS.len() + 1];
    for (j, row) in matrix.iter_mut().enumerate().take(order + 1).skip(1) {
        let weights = basis(order, -(j as f64) * ratio);
        for k in 1..=order {
            row[k] = weights[k][0];
        }
    }
    for degree in 1..=order {
        for j in (degree..=order).rev() {
            for k in 1..=order {
                matrix[j][k] = matrix[j - 1][k] - matrix[j][k];
            }
        }
    }
    matrix
}

fn regrid_row(row: &mut Row, past: &Row, weights: &[Row], order: usize) {
    row[1..].fill(0.0);
    for j in 1..=order {
        for k in 1..=order {
            row[j] += weights[j][k] * past[k];
        }
    }
}
