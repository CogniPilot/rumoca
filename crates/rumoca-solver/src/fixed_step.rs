//! Fixed-grid operations shared by the numerical plugins.

pub mod cartesian;
mod driver;
#[rustfmt::skip]
mod kernels;
pub mod linearly_implicit;

pub(crate) use driver::ExplicitStages;
pub use driver::{FixedStepConfig, FixedStepOptionsKey, FixedStepScheme, fixed_step_integrator};

struct Defaults {
    step: f64,
    order: u32,
    jacobian_reuse: u32,
}

fn defaults() -> Defaults {
    let (step, order, reuse) =
        crate::numerics::time_grid::array_defaults().expect("fixed-step defaults");
    Defaults {
        step,
        order: u32::try_from(order).expect("valid explicit order"),
        jacobian_reuse: u32::try_from(reuse).expect("valid Jacobian lifetime"),
    }
}

pub(crate) fn initial_step() -> f64 {
    defaults().step
}

pub(crate) fn grid_count(stop: f64, step: f64) -> usize {
    kernels::grid_count([stop, step])[0] as usize
}

pub(crate) fn grid_time(index: usize, step: f64) -> f64 {
    kernels::grid_time([index as f64, step])[0]
}

pub(crate) fn duration(start: f64, end: f64) -> f64 {
    kernels::duration([start, end])[0]
}

#[inline]
pub(crate) fn advance(value: f64, step: f64, slope: f64) -> f64 {
    kernels::advance([value, step, slope])[0]
}

pub(crate) fn fraction(start: f64, end: f64, time: f64) -> f64 {
    kernels::fraction([start, end, time])[0]
}

pub(crate) fn linear(start: f64, end: f64, theta: f64) -> f64 {
    kernels::linear([start, end, theta])[0]
}

pub(crate) fn accepted_roundoff(time: f64, duration: f64) -> f64 {
    kernels::roundoff([time, duration])[0]
}

pub(crate) fn sampling_bounds(start: f64, end: f64) -> [f64; 2] {
    kernels::bounds([start, end])
}

/// Return a representable step and its end coordinate. A clipped step
/// lands on the host's exact bound, including across a change of sign.
pub fn bounded_step(now: f64, latest: f64, max_step: Option<f64>, step: f64) -> Option<(f64, f64)> {
    let [length, end] = kernels::interval([now, latest, step, max_step.unwrap_or(step)]);
    (length.is_finite() && length > 0.0 && end.is_finite() && end > now).then_some((length, end))
}

/// Evaluate the linear extension inside a host-checked accepted interval.
pub fn sample(interval: [f64; 2], time: f64, start: &[f64], end: &[f64], states: &mut [f64]) {
    assert_eq!(start.len(), states.len());
    assert_eq!(end.len(), states.len());
    let theta = fraction(interval[0], interval[1], time);
    for ((out, &first), &last) in states.iter_mut().zip(start).zip(end) {
        *out = linear(first, last, theta);
    }
}

/// Advance one certified position and velocity pair.
#[inline]
pub fn cartesian(position: f64, velocity: f64, acceleration: f64, step: f64) -> [f64; 2] {
    kernels::cartesian([position, velocity, acceleration, step])
}

/// One component of the linearly implicit Euler right-hand side.
#[inline]
pub fn right_hand_side(rate: f64, step: f64) -> f64 {
    kernels::right_hand_side([rate, step])[0]
}

/// Apply a component of the solved increment.
#[inline]
pub fn endpoint(start: f64, increment: f64) -> f64 {
    kernels::endpoint([start, increment])[0]
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exact_clipped_end_is_not_reconstructed_from_the_duration() {
        let now = -1.0e16;
        let latest = 1.;
        let (step, end) = bounded_step(now, latest, None, 2.0e16).unwrap();
        assert_ne!(now + step, latest);
        assert_eq!(end, latest);
        assert_eq!(bounded_step(1.0e6, 2.0e6, None, 2.5e-11), None);
        assert_eq!(bounded_step(1., 2., None, 0.), None);
        assert_eq!(bounded_step(1., 1.5, Some(0.1), 1.), Some((0.1, 1.1)));
    }

    #[test]
    fn samples_copy_endpoints_even_when_the_difference_overflows() {
        let mut state = [0.];
        for (time, want) in [(2., f64::MAX), (3., -f64::MAX)] {
            sample([2., 3.], time, &[f64::MAX], &[-f64::MAX], &mut state);
            assert_eq!(state, [want]);
        }
        sample([2., 3.], 2.25, &[1.], &[3.], &mut state);
        assert_eq!(state, [1.5]);
        sample([2., 2.], 2., &[1.], &[3.], &mut state);
        assert_eq!(state, [3.]);
    }

    #[test]
    fn cartesian_drift_uses_the_updated_velocity() {
        assert_eq!(cartesian(3., 1., -2., 0.25), [3.125, 0.5]);
    }
}
