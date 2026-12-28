//! Time-varying `simulate(inputs=...)`: every input spec becomes zero-order-hold
//! breakpoints of one [`InputSchedule`], which the batch run applies as input
//! events at their exact times.
//!
//! An input spec is one of
//! - a number: held constant over the run;
//! - a `(times, values)` pair of equal-length sequences: a zero-order-hold
//!   table, holding `values[i]` on `[times[i], times[i+1])`, the first value
//!   before `times[0]`, and the last value after the final time;
//! - a callable `f(t) -> float`: sampled on the output grid and held between
//!   samples (resolution is the output `dt`).

use pyo3::exceptions::{PyKeyError, PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::{PyMapping, PySequence};
use rumoca_sim::{InputBreakpoint, InputSchedule};

use crate::error::{ApiError, ApiResult};

/// The run window a schedule is built for.
pub(crate) struct InputWindow {
    pub(crate) t_start: f64,
    pub(crate) t_end: f64,
    /// Sampling interval for callable inputs (the output interval).
    pub(crate) sample_dt: f64,
}

/// Build the schedule for `inputs`, checking every name against the model's
/// scalar input names (`known`).
///
/// Coverage exemption: reads Python objects, which exist only under a Python
/// interpreter the coverage run lacks; `tests/api_test.py` drives it in the
/// `build-python-wheels` job.
#[cfg_attr(coverage_nightly, coverage(off))]
pub(crate) fn input_schedule(
    inputs: &Bound<'_, PyAny>,
    known: &[String],
    window: &InputWindow,
) -> ApiResult<InputSchedule> {
    let mapping = inputs.cast::<PyMapping>().map_err(|_| {
        ApiError::Py(PyTypeError::new_err(
            "inputs must be a mapping of input name to a number, a (times, values) pair, \
             or a callable f(t)",
        ))
    })?;
    let mut series = Vec::new();
    for item in mapping.items()?.iter() {
        let (name, spec): (String, Bound<'_, PyAny>) = item.extract()?;
        if !known.contains(&name) {
            return Err(ApiError::Py(PyKeyError::new_err(
                crate::unknown_scalar_message("input", &name, known),
            )));
        }
        let changes = input_series(&name, &spec, window)?;
        series.push((name, changes));
    }
    schedule_from_series(series).map_err(|reason| ApiError::Py(PyValueError::new_err(reason)))
}

/// The `(time, value)` changes one input spec requests, in increasing time.
///
/// Coverage exemption: reads and calls Python objects, which exist only under a Python
/// interpreter the coverage run lacks; `tests/api_test.py` drives it in the
/// `build-python-wheels` job.
#[cfg_attr(coverage_nightly, coverage(off))]
fn input_series(
    name: &str,
    spec: &Bound<'_, PyAny>,
    window: &InputWindow,
) -> ApiResult<Vec<(f64, f64)>> {
    let invalid =
        |reason: String| ApiError::Py(PyValueError::new_err(format!("input {name:?}: {reason}")));
    if spec.is_callable() {
        let sample = |t: f64| {
            let value = spec.call1((t,))?.extract::<f64>().map_err(|_| {
                ApiError::Py(PyTypeError::new_err(format!(
                    "input {name:?}: the callable must return a float (at t={t})"
                )))
            })?;
            Ok((t, value))
        };
        return sample_times(window)
            .map_err(invalid)?
            .into_iter()
            .map(sample)
            .collect();
    }
    if let Ok(value) = spec.extract::<f64>() {
        return Ok(vec![(window.t_start, value)]);
    }
    // A `(times, values)` pair of numeric sequences (tuple, list, or arrays).
    let column = |pair: &Bound<'_, PySequence>, index: usize| {
        pair.get_item(index).ok()?.extract::<Vec<f64>>().ok()
    };
    let table = spec
        .cast::<PySequence>()
        .ok()
        .filter(|pair| pair.len().ok() == Some(2))
        .and_then(|pair| Some((column(pair, 0)?, column(pair, 1)?)));
    match table {
        Some((times, values)) => table_series(times, values, window.t_start).map_err(invalid),
        None => Err(ApiError::Py(PyTypeError::new_err(format!(
            "input {name:?}: expected a number, a (times, values) pair, or a callable f(t); \
             got {}",
            spec.get_type().name()?
        )))),
    }
}

/// One schedule from every input's `(time, value)` changes: changes at one
/// instant share a breakpoint, in the order the inputs were given.
fn schedule_from_series(series: Vec<(String, Vec<(f64, f64)>)>) -> Result<InputSchedule, String> {
    // (time, name, value), in input-major order so a stable sort keeps a
    // deterministic name order within one instant.
    let mut changes: Vec<(f64, String, f64)> = Vec::new();
    for (name, series) in series {
        // Drop repeats so a held value never costs an input event.
        let mut previous: Option<f64> = None;
        for (time, value) in series {
            if previous.is_some_and(|held| held.to_bits() == value.to_bits()) {
                continue;
            }
            previous = Some(value);
            changes.push((time, name.clone(), value));
        }
    }
    changes.sort_by(|a, b| a.0.total_cmp(&b.0));

    let mut breakpoints: Vec<InputBreakpoint> = Vec::new();
    for (time, name, value) in changes {
        match breakpoints.last_mut() {
            Some(last) if last.time.to_bits() == time.to_bits() => last.values.push((name, value)),
            _ => breakpoints.push(InputBreakpoint {
                time,
                values: vec![(name, value)],
            }),
        }
    }
    InputSchedule::new(breakpoints)
}

/// A zero-order-hold table's changes, with its first value also held from
/// `t_start` so the input is defined at initialization.
fn table_series(
    times: Vec<f64>,
    values: Vec<f64>,
    t_start: f64,
) -> Result<Vec<(f64, f64)>, String> {
    if times.len() != values.len() {
        return Err(format!(
            "times and values differ in length ({} vs {})",
            times.len(),
            values.len()
        ));
    }
    if times.is_empty() {
        return Err("the table is empty".to_string());
    }
    if let Some(pair) = times
        .windows(2)
        .find(|pair| pair[1].partial_cmp(&pair[0]) != Some(std::cmp::Ordering::Greater))
    {
        return Err(format!(
            "times must strictly increase ({} then {})",
            pair[0], pair[1]
        ));
    }
    let mut series: Vec<(f64, f64)> = times.into_iter().zip(values).collect();
    if series[0].0 > t_start {
        series.insert(0, (t_start, series[0].1));
    }
    Ok(series)
}

/// The instants a callable input is sampled at: `t_start + k*dt` for every
/// grid point before `t_end`.
fn sample_times(window: &InputWindow) -> Result<Vec<f64>, String> {
    let dt = window.sample_dt;
    if !(dt.is_finite() && dt > 0.0) {
        return Err(format!(
            "a callable input needs a positive output dt, got {dt}"
        ));
    }
    let grid = (0u64..).map(|k| window.t_start + k as f64 * dt);
    Ok(std::iter::once(window.t_start)
        .chain(grid.skip(1).take_while(|t| *t < window.t_end))
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_table_holds_its_first_value_from_the_run_start() {
        assert_eq!(
            table_series(vec![1.0, 2.0], vec![5.0, 7.0], 0.0),
            Ok(vec![(0.0, 5.0), (1.0, 5.0), (2.0, 7.0)])
        );
        assert_eq!(
            table_series(vec![0.0, 2.0], vec![5.0, 7.0], 0.0),
            Ok(vec![(0.0, 5.0), (2.0, 7.0)])
        );
    }

    #[test]
    fn a_malformed_table_is_refused_with_its_reason() {
        let reason = |times: &[f64], values: &[f64]| {
            table_series(times.to_vec(), values.to_vec(), 0.0).unwrap_err()
        };
        assert!(reason(&[0.0, 1.0], &[1.0]).contains("differ in length (2 vs 1)"));
        assert!(reason(&[], &[]).contains("empty"));
        assert!(reason(&[0.0, 0.0], &[1.0, 2.0]).contains("strictly increase (0 then 0)"));
        assert!(reason(&[0.0, f64::NAN], &[1.0, 2.0]).contains("strictly increase"));
    }

    #[test]
    fn a_callable_is_sampled_on_the_output_grid_before_the_stop_time() {
        let window = |sample_dt| InputWindow {
            t_start: 1.0,
            t_end: 2.0,
            sample_dt,
        };
        assert_eq!(sample_times(&window(0.25)), Ok(vec![1.0, 1.25, 1.5, 1.75]));
        // A grid coarser than the run still samples the start.
        assert_eq!(sample_times(&window(5.0)), Ok(vec![1.0]));
        for dt in [0.0, -1.0, f64::NAN] {
            assert!(
                sample_times(&window(dt))
                    .unwrap_err()
                    .contains("positive output dt")
            );
        }
    }

    #[test]
    fn changes_at_one_instant_share_a_breakpoint_and_held_values_cost_none() {
        let schedule = schedule_from_series(vec![
            ("u".to_string(), vec![(0.0, 1.0), (1.0, 1.0), (2.0, 3.0)]),
            ("v".to_string(), vec![(0.0, 4.0), (2.0, 5.0)]),
        ])
        .unwrap();
        let pairs = |values: &[(String, f64)]| -> Vec<(String, f64)> { values.to_vec() };
        assert_eq!(
            schedule.values_at_start(0.0),
            pairs(&[("u".to_string(), 1.0), ("v".to_string(), 4.0)])
        );
        // `u` repeats 1.0 at t = 1, so the only event is the shared one at t = 2.
        let events = schedule.events_within(0.0, 10.0);
        assert_eq!(events.len(), 1);
        assert_eq!(events[0].time, 2.0);
        assert_eq!(
            events[0].values,
            pairs(&[("u".to_string(), 3.0), ("v".to_string(), 5.0)])
        );
        assert!(schedule_from_series(vec![("u".to_string(), vec![(f64::NAN, 1.0)])]).is_err());
    }
}
