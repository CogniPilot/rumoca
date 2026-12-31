//! Backward differences on a uniform grid. Rejected trials use separate
//! storage and cannot alter the last accepted polynomial.

#[cfg(test)]
mod tests;

use super::equations::{Failure, Trial, finite};
use super::{
    MeIntegrationError, MeNumericalFailure, accepted_interval_contains, decay::Series, kernels,
    numerical,
};
use crate::numerics::difference_grid as grid;

const WEIGHTS: [[f64; 3]; 5] = [
    kernels::order_1(),
    kernels::order_2(),
    kernels::order_3(),
    kernels::order_4(),
    kernels::order_5(),
];

// Select a fixed-width instance once per vector. The generated inner loops
// then have constant extents even when a trial changes order.
macro_rules! on_grid {
    ($order:expr, $this:expr, $operation:ident, $($arg:expr),+) => {{
        match $order {
            Order::First => $this.$operation::<1>($($arg),+),
            Order::Second => $this.$operation::<2>($($arg),+),
            Order::Third => $this.$operation::<3>($($arg),+),
            Order::Fourth => $this.$operation::<4>($($arg),+),
            Order::Fifth => $this.$operation::<5>($($arg),+),
        }
    }};
}

/// A degree with coefficients supplied by NumericalDifferentiation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Order {
    First = 1,
    Second,
    Third,
    Fourth,
    Fifth,
}

impl Order {
    const ALL: [Self; WEIGHTS.len()] = [
        Self::First,
        Self::Second,
        Self::Third,
        Self::Fourth,
        Self::Fifth,
    ];

    pub(super) fn index(self) -> usize {
        self as usize
    }

    pub(super) fn from_degree(degree: i64) -> Option<Self> {
        let index = usize::try_from(degree).ok()?.checked_sub(1)?;
        Self::ALL.get(index).copied()
    }

    pub(super) fn error_weights() -> [f64; WEIGHTS.len()] {
        WEIGHTS.map(|values| values[2])
    }

    pub(super) fn alpha(self) -> f64 {
        WEIGHTS[self.index() - 1][1]
    }

    pub(super) fn coefficient(self) -> f64 {
        WEIGHTS[self.index() - 1][2]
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
    pub(super) regular_steps: i64,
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
            row[1] = crate::fixed_step::right_hand_side(rate, h);
        }
    }

    pub(super) fn columns(&self) -> &[f64] {
        self.rows.as_flattened()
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

    pub(super) fn prepare(
        &self,
        step: Step,
        trial: &mut Differences,
    ) -> Result<(), MeIntegrationError> {
        trial.update = Update::Differences(step.order);
        on_grid!(step.order, self, prepare_rows, step.h, trial)
    }

    fn prepare_rows<const K: i64>(
        &self,
        h: f64,
        trial: &mut Differences,
    ) -> Result<(), MeIntegrationError> {
        let changed = h != self.step_size;
        let mut transform = [0.0; WEIGHTS.len() * WEIGHTS.len()];
        if changed {
            grid::array_regrid(K, h, self.step_size, &mut transform).ok_or_else(invalid_grid)?;
        }
        for (i, (&past, row)) in self.rows.iter().zip(&mut trial.rows).enumerate() {
            *row = if changed {
                grid::array_transform_row(K, &transform, past).ok_or_else(invalid_grid)?
            } else {
                past
            };
            [trial.prediction[i], trial.harmonic[i]] = predict(*row, K).ok_or_else(invalid_grid)?;
        }
        Ok(())
    }

    pub(super) fn regular_steps_after(&self, step: Step) -> i64 {
        let same = matches!(self.accepted, Some(Extension::Differences(last))
            if last.h == step.h && last.order == step.order);
        if same {
            self.regular_steps.saturating_add(1)
        } else {
            1
        }
    }

    pub(super) fn accept(&mut self, step: Step, trial: &mut Differences) {
        self.regular_steps = self.regular_steps_after(step);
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
        let [from_left, from_right] =
            kernels::sample_coordinates([self.left_time, self.time, time]);
        match extension {
            Extension::Differences(step) => {
                on_grid!(
                    step.order,
                    self,
                    interpolate_rows,
                    states,
                    from_left,
                    from_right
                )?;
            }
            Extension::Series => self.series.sample(from_left, states),
        }
        finite(states).map_err(|_| numerical(failure, "nonfinite BDF sample"))
    }

    fn interpolate_rows<const K: i64>(
        &self,
        states: &mut [f64],
        from_left: f64,
        from_right: f64,
    ) -> Result<(), MeIntegrationError> {
        let mut weights = [0.0; 2 * WEIGHTS.len()];
        grid::array_weights(K, from_right, &mut weights).ok_or_else(invalid_grid)?;
        for ((out, &left), &row) in states.iter_mut().zip(&self.left).zip(&self.rows) {
            *out = grid::array_interpolate(K, left, row, &weights, from_left)
                .ok_or_else(invalid_grid)?;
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

fn invalid_grid() -> MeIntegrationError {
    numerical(
        MeNumericalFailure::AdvanceExhausted,
        "invalid backward-difference order or storage",
    )
}

#[inline]
fn predict(row: Row, order: i64) -> Option<[f64; 2]> {
    grid::array_predict(order, row, WEIGHTS.map(|values| values[0]))
}

impl Differences {
    pub(super) fn columns(&self) -> &[f64] {
        self.rows.as_flattened()
    }

    pub(super) fn new(width: usize) -> Self {
        Self {
            prediction: vec![0.0; width],
            harmonic: vec![0.0; width],
            rows: vec![Row::default(); width],
            update: Update::Differences(Order::First),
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
            let Some([prediction, harmonic]) = predict(*row, Order::Second.index() as i64) else {
                return false;
            };
            self.prediction[i] = prediction;
            self.harmonic[i] = harmonic;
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
            Update::AnchoredQuadratic => Order::Second,
        };
        on_grid!(
            order,
            self,
            extend_rows,
            states,
            delta,
            midpoint,
            midpoint_rate
        )
    }
    fn extend_rows<const K: i64>(
        &mut self,
        states: &[f64],
        delta: &[f64],
        midpoint: &mut [f64],
        midpoint_rate: &mut [f64],
    ) -> Trial<()> {
        let anchored = matches!(self.update, Update::AnchoredQuadratic);
        let mut weights = [0.0; 2 * WEIGHTS.len()];
        grid::array_weights(K, -0.5, &mut weights).ok_or(Failure::NonFinite)?;
        for (i, row) in self.rows.iter_mut().enumerate() {
            (*row, midpoint[i], midpoint_rate[i]) =
                grid::array_extend(K, anchored, *row, delta[i], states[i], &weights)
                    .ok_or(Failure::NonFinite)?;
            if !midpoint[i].is_finite() || !midpoint_rate[i].is_finite() {
                return Err(Failure::NonFinite);
            }
        }
        Ok(())
    }
}
