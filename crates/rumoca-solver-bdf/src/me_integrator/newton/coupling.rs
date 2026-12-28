//! Estimate cross-state error with the analytic chord already used by Newton.
//! A retained chord supplies a local estimate. The nonlinear flow may vary.

use super::{Failure, History, Newton, Settings, Step, Trial, kernels};

impl Newton {
    /// Reuse the coloring work vectors after the solve. No derivative call,
    /// refactorization or extra history is needed.
    pub(in crate::me_integrator) fn coupled_error(
        &mut self,
        step: Step,
        settings: &Settings,
        history: &History,
        midpoint_rate: &[f64],
    ) -> Trial<f64> {
        if !self.linear.valid || self.current.state.len() < 2 {
            return Ok(0.0);
        }
        let coefficient = step.order.coefficient();
        let uncertainty = &mut self.linear.seed;
        for (i, value) in uncertainty.iter_mut().enumerate() {
            *value = kernels::correction_uncertainty([
                self.current.delta[i],
                self.current.state[i],
                settings.atol[i],
                settings.rtol,
                settings.newton_tolerance,
                coefficient,
            ])[0];
        }
        let rates = &mut self.linear.product;
        rates.fill(0.0);
        for (row, column, derivative) in self.linear.matrix.jacobian_entries() {
            if row != column {
                rates[row] =
                    kernels::coupled_rate([rates[row], derivative, uncertainty[column]])[0];
            }
        }
        let squares = rates.iter().enumerate().map(|(i, &rate)| {
            kernels::coupled_square([
                rate,
                step.h,
                history.value(i),
                self.current.state[i],
                midpoint_rate[i],
                settings.atol[i],
                settings.rtol,
                coefficient,
            ])[0]
        });
        let estimate = settings.norm(squares.sum());
        estimate
            .is_finite()
            .then_some(estimate)
            .ok_or(Failure::NonFinite)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::me_integrator::history::Order;

    /// The third equation reads two signals through a high-gain difference.
    /// Their signed linearized contributions cancel exactly.
    fn estimate(correction: f64, start: f64, midpoint: f64) -> f64 {
        let mut newton = Newton::new(3, &[vec![2], vec![2], vec![]]).unwrap();
        newton.linear.matrix.scatter_column(0, &[0.0, 0.0, 3.2e6]);
        newton.linear.matrix.scatter_column(1, &[0.0, 0.0, -3.2e6]);
        newton.linear.valid = true;
        newton
            .current
            .delta
            .copy_from_slice(&[correction, correction, 0.0]);
        let step = Step {
            end: 0.001,
            h: 0.001,
            order: Order::FIRST,
        };
        let settings = Settings {
            rtol: 1e-6,
            initial: step.h,
            atol: vec![1e-6; 3],
            newton_tolerance: 0.001,
        };
        let mut history = History::new(3);
        history.restart(0.0, &[0.0, 0.0, start], &[0.0; 3], step.h);
        newton
            .coupled_error(step, &settings, &history, &[0.0, 0.0, midpoint])
            .unwrap()
    }

    #[test]
    fn independent_errors_can_move_a_sensitive_neighbour_despite_signed_cancellation() {
        // First order has error coefficient 0.315. Each source contributes
        // 1.008 tolerance units to the third equation before RMS scaling.
        let error = estimate(1e-9, 2.5e-6, 0.0);
        assert!((1.16..1.17).contains(&error), "{error}");
        assert_eq!(estimate(0.0, 2.5e-6, 0.0), 0.0);
        assert_eq!(estimate(1e-9, 0.0, 0.0), 0.0);
    }

    #[test]
    fn the_extra_estimate_respects_the_newton_budget_and_resolved_excursion() {
        assert_eq!(estimate(1e-6, 2.5e-6, 0.0), estimate(1e-3, 2.5e-6, 0.0));
        let moving = estimate(1e-6, 1.0, 0.0);
        assert!(moving < 1e-4);
        assert_eq!(estimate(1e-6, 1e-4, 1e3), moving);
    }
}
