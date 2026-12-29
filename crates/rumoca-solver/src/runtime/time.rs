use crate::numerics::time_grid;

pub fn stop_time_reached_with_tol(t: f64, t_end: f64) -> bool {
    t >= t_end || time_match_with_tol(t, t_end)
}

pub fn time_match_with_tol(a: f64, b: f64) -> bool {
    crate::timeline::sample_time_match_with_tol(a, b)
}

pub fn time_advanced_with_tol(previous_t: f64, current_t: f64) -> bool {
    current_t > previous_t && !time_match_with_tol(previous_t, current_t)
}

pub fn event_solver_step_cap(dt: Option<f64>) -> f64 {
    time_grid::array_event_step_cap(dt.unwrap_or(f64::INFINITY)).expect("scalar event step cap")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stop_time_reached_uses_tolerance() {
        assert!(stop_time_reached_with_tol(1.0, 1.0));
        assert!(stop_time_reached_with_tol(0.999_999_999_999_9, 1.0));
        assert!(!stop_time_reached_with_tol(0.99, 1.0));
    }

    #[test]
    fn time_match_uses_symmetric_tolerance() {
        assert!(time_match_with_tol(1.0, 1.0));
        assert!(time_match_with_tol(1.0, 1.0 + 5.0e-13));
        assert!(!time_match_with_tol(1.0, 1.0 + 1.0e-6));
    }

    #[test]
    fn time_advanced_requires_progress_beyond_tolerance() {
        assert!(!time_advanced_with_tol(1.0, 1.0));
        assert!(!time_advanced_with_tol(1.0, 1.0 + 1.0e-13));
        assert!(time_advanced_with_tol(1.0, 1.0 + 1.0e-4));
    }
}
