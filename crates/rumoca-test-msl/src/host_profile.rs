//! The host a shard ran on, as the MSL speed gauge needs it: the runner's CPU
//! model, and what the CPU charges for a multiply on subnormal values against
//! the same multiply on normal values.
//!
//! Hosted runners of one image come with different CPUs, and some charge two
//! orders of magnitude more for subnormal arithmetic (measured on the MSL
//! shards: an Intel Xeon 6975P-C about 245x for a multiply, an AMD EPYC 7763
//! about 1x). A model that computes subnormal values runs at that cost, which
//! the gauge's OMC calibration set does not see. These readings let the gauge
//! tell a host-class cost from a rumoca slowdown.

use std::hint::black_box;
use std::time::Instant;

/// The CPU model named by a `/proc/cpuinfo` text, if any.
pub fn parse_cpu_model(cpuinfo: &str) -> Option<String> {
    cpuinfo
        .lines()
        .find(|line| line.starts_with("model name"))
        .and_then(|line| line.split_once(':'))
        .map(|(_, model)| model.trim().to_string())
        .filter(|model| !model.is_empty())
}

/// This host's CPU model, read from `/proc/cpuinfo` (Linux only).
pub fn runner_cpu_model() -> Option<String> {
    parse_cpu_model(&std::fs::read_to_string("/proc/cpuinfo").ok()?)
}

/// The cost ratio of a subnormal run over a normal one, when both were timed.
pub fn cost_ratio(normal_seconds: f64, subnormal_seconds: f64) -> Option<f64> {
    (normal_seconds > 0.0 && subnormal_seconds.is_finite() && subnormal_seconds > 0.0)
        .then_some(subnormal_seconds / normal_seconds)
}

const LANES: usize = 1024;
const PASSES: usize = 4000;
const ROUNDS: usize = 3;
/// The lanes' value on the subnormal run, well inside the subnormal range.
const SUBNORMAL_BASE: f64 = f64::MIN_POSITIVE * 1e-3;
/// A factor and its near-inverse: their product keeps a lane near its value.
const UP: f64 = 1.000_000_1;
const DOWN: f64 = 0.999_999_9;

/// Multiply `LANES` values held near `base` by a factor and its near-inverse,
/// `PASSES` times, and return the wall time. A subnormal `base` stays
/// subnormal for the whole run.
fn time_multiplies(base: f64) -> f64 {
    let up = black_box(UP);
    let down = black_box(DOWN);
    let mut lanes = (0..LANES)
        .map(|i| base * (1.0 + i as f64 * 1e-6))
        .collect::<Vec<_>>();
    let start = Instant::now();
    for _ in 0..PASSES {
        for lane in &mut lanes {
            *lane = *lane * up * down;
        }
        black_box(&mut lanes);
    }
    let elapsed = start.elapsed().as_secs_f64();
    black_box(lanes.iter().sum::<f64>());
    elapsed
}

/// What this host charges for a subnormal multiply against a normal one: the
/// median of a few rounds of the same multiply chain on normal and on subnormal
/// values. About 1 on hosts that handle subnormals in hardware.
pub fn subnormal_multiply_ratio() -> Option<f64> {
    let mut ratios = (0..ROUNDS)
        .filter_map(|_| cost_ratio(time_multiplies(1.0), time_multiplies(SUBNORMAL_BASE)))
        .collect::<Vec<_>>();
    ratios.sort_by(f64::total_cmp);
    ratios.get(ratios.len() / 2).copied()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_cpu_model_is_read_from_the_first_model_name_line() {
        // In /proc/cpuinfo the numeric `model` line comes before `model name`.
        let cpuinfo = "processor\t: 0\nvendor_id\t: GenuineIntel\ncpu family\t: 6\nmodel\t\t: 173\nmodel name\t: Intel(R) Xeon(R) 6975P-C\nflags\t: fpu\n\nprocessor\t: 1\nmodel\t\t: 173\nmodel name\t: Intel(R) Xeon(R) 6975P-C\n";
        assert_eq!(
            parse_cpu_model(cpuinfo).as_deref(),
            Some("Intel(R) Xeon(R) 6975P-C")
        );
        assert_eq!(parse_cpu_model("processor\t: 0\nflags\t: fpu\n"), None);
        assert_eq!(parse_cpu_model("model name\t:   \n"), None);
    }

    #[test]
    fn a_cost_ratio_needs_two_positive_timings() {
        assert_eq!(cost_ratio(0.01, 2.45), Some(245.0));
        assert_eq!(cost_ratio(0.0, 1.0), None);
        assert_eq!(cost_ratio(1.0, 0.0), None);
        assert_eq!(cost_ratio(1.0, f64::INFINITY), None);
    }

    /// The kernel really runs on subnormal values: its lanes stay subnormal for
    /// the whole run, so a host that charges for them shows it.
    #[test]
    fn the_subnormal_lanes_stay_subnormal() {
        let mut lane = SUBNORMAL_BASE;
        for _ in 0..PASSES {
            lane = lane * UP * DOWN;
            assert!(lane.is_subnormal(), "{lane:e}");
        }
    }

    /// On Linux the runner's CPU model is read from this host's /proc/cpuinfo.
    #[cfg(target_os = "linux")]
    #[test]
    fn this_host_names_its_cpu() {
        let model = runner_cpu_model().expect("/proc/cpuinfo names a model");
        assert!(!model.is_empty());
    }

    #[test]
    fn this_host_gives_a_reading() {
        let ratio = subnormal_multiply_ratio().expect("a reading");
        assert!(ratio > 0.0 && ratio.is_finite(), "{ratio}");
    }
}
