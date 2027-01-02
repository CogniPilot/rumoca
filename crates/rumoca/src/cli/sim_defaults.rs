//! Defaults a direct `rumoca sim` or `rumoca sim bench` run takes from the model.

use rumoca_sim::{SimOptions, SimSolverMode};

/// The `(t_start, t_end)` window of a direct run. It starts at the model's
/// `experiment(StartTime)` when finite, else 0. It ends at `--t-end` if given,
/// else at the model's `experiment(StopTime)` when finite and at or after the start,
/// else one time unit after the start. `experiment(Tolerance)` and
/// `experiment(Solver)` are honored the same way.
pub(crate) fn direct_sim_window(
    t_end: Option<f64>,
    start_time: Option<f64>,
    stop_time: Option<f64>,
) -> (f64, f64) {
    let t_start = start_time.filter(|start| start.is_finite()).unwrap_or(0.0);
    let t_end = t_end
        .or(stop_time.filter(|stop| stop.is_finite() && *stop >= t_start))
        .unwrap_or(t_start + 1.0);
    (t_start, t_end)
}

/// The window of a direct `rumoca sim` run of `result`.
pub(super) fn sim_window(
    args: &super::SimCommandArgs,
    result: &rumoca_compile::compile::DaeCompilationResult,
) -> (f64, f64) {
    direct_sim_window(
        args.t_end,
        result.experiment_start_time,
        result.experiment_stop_time,
    )
}

/// A direct batch end is an absolute time. Equal endpoints request the
/// initialized sample, including at a nonzero experiment start. Compare the
/// resolved endpoints directly so the check neither rounds nor shifts them.
pub(super) fn checked_run_window((start, end): (f64, f64)) -> anyhow::Result<(f64, f64)> {
    anyhow::ensure!(
        start.is_finite() && end.is_finite() && start <= end,
        "simulation times must be finite and the end must not precede the start"
    );
    Ok((start, end))
}

/// Both batch commands validate resolved settings before solver preparation.
pub(crate) fn checked_batch_window(
    window: (f64, f64),
    dt: Option<f64>,
    atol: Option<f64>,
    rtol: Option<f64>,
) -> anyhow::Result<(f64, f64)> {
    let window = checked_run_window(window)?;
    rumoca_core::scenario_config::validate_scenario_sim_numbers(None, dt, atol, rtol)
        .map_err(anyhow::Error::msg)?;
    Ok(window)
}

/// Options of a direct `sim` run. Explicit --atol/--rtol override the backend
/// default so a host's tolerance policy can be reproduced exactly from the CLI.
pub(crate) fn direct_sim_options(
    window: (f64, f64),
    dt: Option<f64>,
    solver_mode: SimSolverMode,
    atol: Option<f64>,
    rtol: Option<f64>,
) -> SimOptions {
    let mut opts = SimOptions {
        t_start: window.0,
        t_end: window.1,
        dt,
        solver_mode,
        backend_options: None,
        ..SimOptions::default()
    };
    if let Some(atol) = atol {
        opts.atol = atol;
    }
    if let Some(rtol) = rtol {
        opts.rtol = rtol;
    }
    opts
}

#[cfg(test)]
mod tests {
    use super::direct_sim_window;

    #[test]
    fn direct_run_admits_initial_samples_and_rejects_invalid_windows() {
        for start in [0.0, 2.0] {
            let initial = direct_sim_window(Some(start), Some(start), Some(start + 1.0));
            assert_eq!(super::checked_run_window(initial).unwrap(), (start, start));
            let reversed = direct_sim_window(Some(start - 1.0), Some(start), None);
            assert!(super::checked_run_window(reversed).is_err());
        }
        for end in [f64::NEG_INFINITY, f64::INFINITY, f64::NAN] {
            assert!(super::checked_run_window((0.0, end)).is_err());
        }
    }

    #[test]
    fn the_window_follows_the_experiment_unless_overridden() {
        assert_eq!(direct_sim_window(None, None, None), (0.0, 1.0));
        assert_eq!(direct_sim_window(None, None, Some(2.5)), (0.0, 2.5));
        assert_eq!(direct_sim_window(None, Some(1.0), Some(3.0)), (1.0, 3.0));
        assert_eq!(
            direct_sim_window(Some(4.0), Some(1.0), Some(3.0)),
            (1.0, 4.0)
        );
        // A stop equal to the start is a zero-length experiment (MLS 3.7 18.4),
        // as OMC runs it; a stop before the start is not a window, and one
        // unit follows the start.
        assert_eq!(direct_sim_window(None, Some(2.0), Some(2.0)), (2.0, 2.0));
        assert_eq!(direct_sim_window(None, None, Some(0.0)), (0.0, 0.0));
        assert_eq!(direct_sim_window(None, Some(2.0), Some(1.0)), (2.0, 3.0));
        // A non-finite start falls back to 0, so a stop of 0 is zero-length too.
        assert_eq!(
            direct_sim_window(None, Some(f64::NAN), Some(0.0)),
            (0.0, 0.0)
        );
        assert_eq!(
            direct_sim_window(None, Some(f64::NAN), Some(2.0)),
            (0.0, 2.0)
        );
    }
}
