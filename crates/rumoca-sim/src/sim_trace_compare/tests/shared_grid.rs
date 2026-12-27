//! The shared comparison grid reads every channel exactly as a lone read
//! does (`grid` module).
//!
//! The oracle is the comparator's pre-change grid and interpolation code,
//! kept verbatim and independent of the `grid` module, so a change to the
//! shared tie handling cannot make both sides agree by changing both.

use super::*;
use crate::sim_trace_compare::grid::{Bracket, GridCell, Interp, bracket, eval};
use rumoca_ir_solve::{SolvePhasor, SolvePhasorComponents, SolvePhasorFunction};
use std::f64::consts::PI;

/// The comparator's grid and interpolation before the shared grid, verbatim.
mod pre_change;

/// A sorted time vector with exact duplicates, signed zeros, one-ulp and
/// sub-`GRID_DEDUP_EPS` neighbours and ordinary steps.
fn times_strategy() -> impl Strategy<Value = Vec<f64>> {
    (
        prop_oneof![Just(0.0), Just(-0.0), -1.0..1.0f64],
        prop::collection::vec(0u8..6, 0..40),
        prop::collection::vec(1.0e-3..0.1f64, 40),
    )
        .prop_map(|(start, steps, gaps)| {
            let mut times = vec![start];
            for (step, gap) in steps.into_iter().zip(gaps) {
                let last = *times.last().unwrap();
                times.push(match step {
                    0 => last,
                    1 if last == 0.0 => -last,
                    1 => last.next_up(),
                    2 => last + 0.5 * GRID_DEDUP_EPS,
                    _ => last + gap,
                });
            }
            times
        })
}

fn value_strategy() -> impl Strategy<Value = Option<f64>> {
    prop_oneof![
        Just(None),
        Just(Some(0.0)),
        Just(Some(-0.0)),
        Just(Some(PI)),
        Just(Some(-PI)),
        Just(Some(1.0e300)),
        (-1.0e3..1.0e3f64).prop_map(Some),
    ]
}

/// Every time worth reading `times` at: each sample, its neighbours one ulp
/// and half a dedup epsilon away, each midpoint, both sides of the range,
/// and NaN.
fn read_times(times: &[f64]) -> Vec<f64> {
    let mut reads = vec![f64::NAN];
    if let (Some(&first), Some(&last)) = (times.first(), times.last()) {
        reads.extend([first - 1.0, last + 1.0]);
    }
    for pair in times.windows(2) {
        reads.push(0.5 * (pair[0] + pair[1]));
    }
    for &t in times {
        reads.extend([t, t.next_down(), t.next_up(), t + 0.5 * GRID_DEDUP_EPS]);
    }
    reads
}

fn bits(value: Option<f64>) -> Option<u64> {
    value.map(f64::to_bits)
}

/// Independent construction from the original comparison times. At a
/// repeated time the first row is the limit from below. Intermediate
/// iterations have no duration and the last row is still the point read.
fn interval_endpoints(
    grid: Vec<f64>,
    a: &[f64],
    b: &[f64],
    held: bool,
) -> Vec<(u64, Bracket, Bracket)> {
    let mut expected = Vec::new();
    for t in grid {
        let incoming = |times: &[f64]| {
            let first = times.partition_point(|x| *x < t);
            if times.get(first + 1) == Some(&t) {
                Bracket::LeftLimit(first)
            } else {
                bracket(times, t)
            }
        };
        let point = (t.to_bits(), bracket(a, t), bracket(b, t));
        let left = (t.to_bits(), incoming(a), incoming(b));
        if !held && !expected.is_empty() && left != point {
            expected.push(left);
        }
        expected.push(point);
    }
    expected
}

proptest! {
    /// Reading a channel through a bracket gives the pre-change lone read's
    /// bits, for every rule, at every time worth reading.
    #[test]
    fn a_read_through_a_bracket_is_the_pre_change_read(
        (times, values) in times_strategy().prop_flat_map(|times| {
            let len = times.len();
            (Just(times), prop::collection::vec(value_strategy(), len..=len))
        }),
        short in any::<bool>(),
    ) {
        // A values vector of the wrong length must fail as it did.
        let values = if short { &values[1..] } else { &values[..] };
        for t in read_times(&times) {
            let at = bracket(&times, t);
            prop_assert_eq!(
                bits(eval(&times, values, t, at, Interp::Linear)),
                bits(pre_change::interp_linear(&times, values, t)),
            );
            prop_assert_eq!(
                bits(eval(&times, values, t, at, Interp::Arc)),
                bits(pre_change::interp_linear_by(&times, values, t, |v0, v1| {
                    pre_change::shortest_arc(v1 - v0)
                })),
            );
            prop_assert_eq!(
                bits(eval(&times, values, t, at, Interp::StepHold)),
                bits(pre_change::interp_step_hold(&times, values, t)),
            );
        }
    }

    /// Each settled read preserves the original time and both brackets.
    /// Only a continuous interval can require a second, incoming read.
    #[test]
    fn the_shared_grid_preserves_point_reads_and_both_event_limits(
        rumoca in times_strategy(),
        omc in times_strategy(),
        window in prop::option::of((-1.0..1.0f64, 0.0..2.0f64)),
    ) {
        let window = window.map(|(start, length)| (start, start + length));
        let cell = GridCell::new(&rumoca, &omc, window);
        for use_step_hold in [false, true] {
            let expected = pre_change::channel_comparison_grid(window, &rumoca, &omc, use_step_hold);
            let shared = cell.grid(use_step_hold);
            prop_assert_eq!(
                shared.map(|grid| grid.probes().iter()
                    .map(|p| (p.t.to_bits(), p.rumoca, p.omc)).collect::<Vec<_>>()),
                expected.map(|grid| interval_endpoints(grid, &rumoca, &omc, use_step_hold)),
            );
        }
    }
}

#[test]
fn a_time_outside_or_in_an_empty_vector_has_no_bracket() {
    assert_eq!(bracket(&[], 0.0), Bracket::Outside);
    assert_eq!(bracket(&[0.0, 1.0], -1.0), Bracket::Outside);
    assert_eq!(bracket(&[0.0, 1.0], 2.0), Bracket::Outside);
    assert_eq!(bracket(&[0.0, 1.0], 0.5), Bracket::Before(1));
}

/// The trace of an angle `y` of the step-held phasor `(y.re, y.im)`.
fn step_held_phasor_trace(model: &str, times: Vec<f64>, channels: [Vec<f64>; 3]) -> SimTrace {
    let mut trace = trace(
        model,
        times,
        vec!["y", "y.re", "y.im"],
        channels.into_iter().collect(),
    );
    trace.variable_meta = Some(
        ["y", "y.re", "y.im"]
            .into_iter()
            .map(|name| SimTraceVariableMeta {
                name: name.to_string(),
                role: Some("algebraic".to_string()),
                value_type: Some("Real".to_string()),
                variability: Some(
                    if name == "y" {
                        "continuous"
                    } else {
                        "discrete"
                    }
                    .to_string(),
                ),
                time_domain: None,
                state_coordinate: None,
                phasor: (name == "y").then(|| SolvePhasor {
                    function: SolvePhasorFunction::Angle,
                    components: Some(SolvePhasorComponents {
                        re: "y.re".to_string(),
                        im: "y.im".to_string(),
                    }),
                }),
            })
            .collect(),
    );
    trace
}

/// A continuous angle whose step-held components switch on at an event.
/// Rumoca records the angle's left limit at `event.next_down()`, which the
/// continuous grid keeps apart from `event`. There the zero test reads the
/// components by their own step-held rule, which takes the settled value
/// at `event`: the phasor is not zero at the left limit, so that sample is
/// scored, and only the samples before it are dropped.
#[test]
fn a_continuous_left_limit_reads_step_held_components_by_their_own_rule() {
    let event = 0.5_f64;
    let omc_times = (0..=100).map(|i| f64::from(i) / 100.0).collect::<Vec<_>>();
    let mut rumoca_times = omc_times.clone();
    let at_event = rumoca_times.iter().position(|&t| t == event).unwrap();
    rumoca_times.insert(at_event, event.next_down());
    let on = |t: f64| if t < event { 0.0 } else { 1.0 };
    let channels = |times: &[f64], zero_angle: f64| {
        let column = |f: &dyn Fn(f64) -> f64| times.iter().map(|&t| f(t)).collect::<Vec<_>>();
        [
            column(&|t| {
                if t < event {
                    zero_angle
                } else {
                    0.5_f64.atan()
                }
            }),
            column(&on),
            column(&|t| 0.5 * on(t)),
        ]
    };
    let rumoca =
        step_held_phasor_trace("rumoca", rumoca_times.clone(), channels(&rumoca_times, -PI));
    let omc = step_held_phasor_trace("omc", omc_times.clone(), channels(&omc_times, 0.0));

    let metric = compare_model_traces("LeftLimit", &rumoca, &omc, None).expect("traces compare");
    let angle = metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == "y")
        .expect("the angle is compared");

    // The pre-change zero test over the pre-change continuous grid.
    let grid = pre_change::channel_comparison_grid(None, &rumoca_times, &omc_times, false).unwrap();
    let zero_in = |times: &[f64], channels: &[Vec<f64>; 3], t: f64| {
        let read = |k: usize| {
            let values = channels[k].iter().copied().map(Some).collect::<Vec<_>>();
            pre_change::interp_step_hold(times, &values, t).unwrap()
        };
        read(1).hypot(read(2)) == 0.0
    };
    let (rumoca_channels, omc_channels) = (channels(&rumoca_times, -PI), channels(&omc_times, 0.0));
    let dropped = grid
        .iter()
        .filter(|&&t| {
            zero_in(&rumoca_times, &rumoca_channels, t) && zero_in(&omc_times, &omc_channels, t)
        })
        .count();
    assert_eq!(
        dropped,
        grid.iter().filter(|&&t| t < event.next_down()).count()
    );
    assert_eq!(
        angle.phasor.as_ref().map(|p| p.undefined_samples),
        Some(dropped)
    );
}
