//! Running simulation requests off the GIL: one run for `Model.simulate`, many
//! on worker threads for `Model.simulate_batch`.

use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Instant;

use pyo3::exceptions::{PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::PyMapping;
use rumoca_sim::{InputSchedule, SimOptions, SimResult};

use crate::error::{ApiError, ApiResult};

/// One run: its options and, only when the caller passed `inputs=`, the input
/// schedule. A run without one takes the unscheduled simulation entry.
pub(crate) struct RunRequest {
    pub(crate) opts: SimOptions,
    pub(crate) schedule: Option<InputSchedule>,
}

/// A run's outcome (error rendered) and its wall time in seconds.
pub(crate) type TimedOutcome = (Result<SimResult, String>, f64);

pub(crate) fn timed_simulation(dae: &rumoca_ir_dae::Dae, request: &RunRequest) -> TimedOutcome {
    let started = Instant::now();
    let sim = match &request.schedule {
        None => rumoca_sim::simulate_with_diagnostics(dae, &request.opts),
        Some(schedule) => rumoca_sim::simulate_with_input_schedule(dae, &request.opts, schedule),
    }
    .map_err(|error| format!("{error}"));
    (sim, started.elapsed().as_secs_f64())
}

/// Run every request on `workers` threads, which pull the next unclaimed run
/// index so uneven run times balance; outcomes come back in request order.
pub(crate) fn run_parallel(
    dae: &rumoca_ir_dae::Dae,
    requests: &[RunRequest],
    workers: usize,
) -> Vec<TimedOutcome> {
    if workers <= 1 {
        return requests
            .iter()
            .map(|request| timed_simulation(dae, request))
            .collect();
    }
    let next = AtomicUsize::new(0);
    let slots: Vec<Mutex<Option<TimedOutcome>>> =
        requests.iter().map(|_| Mutex::new(None)).collect();
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| claim_runs(dae, requests, &next, &slots));
        }
    });
    slots
        .into_iter()
        .map(|slot| {
            slot.into_inner()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .unwrap_or_else(|| (Err("run did not complete".to_string()), 0.0))
        })
        .collect()
}

/// One worker: claim the next unclaimed run until none is left.
fn claim_runs(
    dae: &rumoca_ir_dae::Dae,
    requests: &[RunRequest],
    next: &AtomicUsize,
    slots: &[Mutex<Option<TimedOutcome>>],
) {
    while let Some((index, request)) = {
        let index = next.fetch_add(1, Ordering::Relaxed);
        requests.get(index).map(|request| (index, request))
    } {
        let outcome = timed_simulation(dae, request);
        *slots[index]
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(outcome);
    }
}

/// Expand a batch argument that is either one mapping shared by every run or
/// a sequence of `runs` mappings, one per run.
///
/// Coverage exemption: reads Python objects, which exist only under a Python
/// interpreter the coverage run lacks; `tests/api_test.py` drives it in the
/// `build-python-wheels` job.
#[cfg_attr(coverage_nightly, coverage(off))]
pub(crate) fn per_run<'py>(
    value: Option<&Bound<'py, PyAny>>,
    runs: usize,
    what: &str,
) -> ApiResult<Vec<Option<Bound<'py, PyAny>>>> {
    let Some(value) = value else {
        return Ok(vec![None; runs]);
    };
    if value.cast::<PyMapping>().is_ok() {
        return Ok(vec![Some(value.clone()); runs]);
    }
    let items: Vec<Bound<'py, PyAny>> = value.extract().map_err(|_| {
        ApiError::Py(PyTypeError::new_err(format!(
            "{what} must be a mapping shared by every run or a sequence of one mapping per run"
        )))
    })?;
    if items.len() != runs {
        return Err(ApiError::Py(PyValueError::new_err(format!(
            "{what} has {} entries but params has {runs}",
            items.len()
        ))));
    }
    Ok(items.into_iter().map(Some).collect())
}

/// Name the batch run an argument error belongs to, keeping its exception type.
///
/// Coverage exemption: reads Python objects, which exist only under a Python
/// interpreter the coverage run lacks; `tests/api_test.py` drives it in the
/// `build-python-wheels` job.
#[cfg_attr(coverage_nightly, coverage(off))]
pub(crate) fn prefix_run_error(py: Python<'_>, index: usize, error: ApiError) -> ApiError {
    let error: PyErr = error.into();
    let value = error.value(py);
    // `args[0]` is the bare message (a KeyError's `str()` would re-quote it).
    let detail = value
        .getattr("args")
        .and_then(|args| args.get_item(0))
        .and_then(|arg| arg.extract::<String>())
        .unwrap_or_else(|_| value.to_string());
    ApiError::Py(PyErr::from_type(
        error.get_type(py),
        format!("run {index}: {detail}"),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{CompileSession, Source, compile_source_in_session};
    use rumoca_compile::compile::SessionConfig;
    use rumoca_sim::InputBreakpoint;

    const DRIVEN_DECAY: &str = "model DrivenDecay
  parameter Real k = 1;
  input Real u;
  Real x(start=0, fixed=true);
equation
  der(x) = -k*x + u;
end DrivenDecay;";

    fn step_to(name: &str, value: f64) -> Option<InputSchedule> {
        let point = |time, value| InputBreakpoint {
            time,
            values: vec![(name.to_string(), value)],
        };
        Some(InputSchedule::new(vec![point(0.0, 0.0), point(1.0, value)]).unwrap())
    }

    fn request(k: f64, schedule: Option<InputSchedule>) -> RunRequest {
        let opts = SimOptions {
            t_end: 3.0,
            dt: Some(0.01),
            param_overrides: vec![("k".to_string(), k)],
            ..SimOptions::default()
        };
        RunRequest { opts, schedule }
    }

    fn final_x(outcome: &TimedOutcome) -> f64 {
        let sim = outcome.0.as_ref().expect("the run should simulate");
        let column = sim.names.iter().position(|name| name == "x").unwrap();
        *sim.data[column].last().unwrap()
    }

    /// Worker threads return every run in request order, each with its own
    /// parameters and schedule, and a failed run fails only its own slot.
    #[test]
    fn parallel_runs_keep_request_order_and_isolate_a_failed_run() {
        let mut session = CompileSession::new(SessionConfig::default());
        let (result, _) = compile_source_in_session(
            &mut session,
            DRIVEN_DECAY,
            Some("DrivenDecay"),
            Source::Inline("DrivenDecay.mo"),
            &[],
        )
        .unwrap();
        let gains = [0.5, 1.0, 2.0, 4.0];
        let mut requests: Vec<RunRequest> = gains
            .iter()
            .map(|k| request(*k, step_to("u", 1.0)))
            .collect();
        let mut constant = request(1.0, None);
        constant.opts.initial_inputs = vec![("u".to_string(), 2.0)];
        requests.push(constant);
        requests.push(request(1.0, step_to("missing", 1.0)));

        let serial = run_parallel(&result.dae, &requests, 1);
        let threaded = run_parallel(&result.dae, &requests, 3);
        assert_eq!(serial.len(), requests.len());
        assert_eq!(threaded.len(), requests.len());
        for (index, k) in gains.iter().enumerate() {
            // x(3) of der(x) = -k*x + u with u stepping 0 -> 1 at t = 1.
            let exact = (1.0 - (-k * 2.0).exp()) / k;
            assert!((final_x(&threaded[index]) - exact).abs() < 1.0e-5);
            assert_eq!(final_x(&serial[index]), final_x(&threaded[index]));
        }
        // No schedule: the unscheduled entry holds `u` at its initial 2.
        assert!((final_x(&threaded[4]) - 2.0 * (1.0 - (-3.0f64).exp())).abs() < 1.0e-5);
        for outcomes in [&serial, &threaded] {
            let message = outcomes[5].0.as_ref().unwrap_err();
            assert!(message.contains("missing"), "{message}");
        }
    }
}
