//! Estimate cross-state error with the analytic chord already used by Newton.
//! A retained chord supplies a local estimate. The nonlinear flow may vary.

use super::{Failure, History, Newton, Settings, Step, Trial, controller};

impl Newton {
    pub(in crate::fmi_me::bdf) fn coupled_error(
        &mut self,
        step: Step,
        settings: &Settings,
        history: &History,
        midpoint_rate: &[f64],
    ) -> Trial<f64> {
        if !self.linear.valid || self.current.state.len() < 2 {
            return Ok(0.0);
        }
        let (rows, columns, values) = self
            .linear
            .matrix
            .modelica_entries()
            .ok_or(Failure::NonFinite)?;
        let estimate = controller::array_coupled_error(
            (self.current.state.len(), values.len()),
            &mut self.coupling,
            history.columns(),
            &self.current.state,
            &self.current.delta,
            midpoint_rate,
            &settings.atol,
            settings.rtol,
            settings.newton_tolerance,
            step.h,
            step.order.coefficient(),
            rows,
            columns,
            values,
        )
        .ok_or(Failure::NonFinite)?;
        estimate
            .is_finite()
            .then_some(estimate)
            .ok_or(Failure::NonFinite)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::fmi_me::bdf::history::Order;

    /// The third equation reads two signals through a high-gain difference.
    /// Their signed linearized contributions cancel exactly.
    fn sensitivity(delta: [f64; 3], start: [f64; 3], midpoint: f64) -> f64 {
        let mut newton = Newton::new(3, &[vec![2], vec![2], vec![]]).unwrap();
        newton.linear.matrix.scatter_column(0, &[0.0, 0.0, 3.2e6]);
        newton.linear.matrix.scatter_column(1, &[0.0, 0.0, -3.2e6]);
        newton.linear.matrix.prepare_repeated_solve();
        newton.linear.valid = true;
        newton.current.delta.copy_from_slice(&delta);
        let step = Step {
            end: 0.001,
            h: 0.001,
            order: Order::First,
        };
        let settings = Settings {
            rtol: 1e-6,
            initial: step.h,
            atol: vec![1e-6; 3],
            newton_tolerance: 0.001,
        };
        let mut history = History::new(3);
        history.restart(0.0, &start, &[0.0; 3], step.h);
        newton
            .coupled_error(step, &settings, &history, &[0.0, 0.0, midpoint])
            .unwrap()
    }

    fn estimate(correction: f64, start: f64, midpoint: f64) -> f64 {
        sensitivity([correction, correction, 0.0], [0.0, 0.0, start], midpoint)
    }

    #[test]
    fn a_common_time_shift_does_not_excite_the_stiff_difference() {
        // The first two states move in opposite directions and at different
        // speeds. All three corrections represent the same time shift.
        let start = [0.5, -0.25, 1.0];
        let delta = [1e-6, -5e-7, 2e-6];
        assert_eq!(sensitivity(delta, start, 0.0), 0.0);
        assert!(sensitivity([1e-6, -5e-7, 0.0], start, 0.0) > 0.0);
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
