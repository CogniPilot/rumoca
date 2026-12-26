//! Rule B's class term: a CPU class that charges for arithmetic on subnormal
//! values, judged by a same-run control with subnormals flushed.
//!
//! Hosted runners of one image come with different CPUs, and some charge two
//! orders of magnitude more for a subnormal multiply than others. A model that
//! computes subnormal values then runs many times slower on that class with
//! no change in rumoca, and the speed gauge's calibration set does not see it.
//!
//! When a re-measured Sim stage is still over its budget on a runner whose
//! measured subnormal multiply cost `r_s` exceeds [`CHARGING_R_S`], the
//! re-measure times the model once more with subnormals flushed in the
//! simulation run, as a timing-only control that writes no trace
//! ([`FlushedControl`]). The stage is then judged on its charge-free time: the
//! flushed time scaled to the plain run's step count. It fits when that time,
//! divided by the shard speed, fits the same plain budget every model meets,
//! and only when the flushed run took the same steps (within [`STEP_BAND`]).
//! A slowdown of rumoca shows in the flushed time as well, so it is never
//! passed; a control that did not run, or ran outside the step band, leaves
//! the stage inconclusive, never a pass. Nothing is stored between runs.

use serde::{Deserialize, Serialize};

/// A class charges for subnormal arithmetic above this multiply cost.
pub const CHARGING_R_S: f64 = 10.0;
/// How far the flushed run's step count may move from the plain run's, as a
/// fraction, and still be the same run.
pub const STEP_BAND: f64 = 0.05;

/// The runner a shard ran on: its CPU model and measured subnormal multiply
/// cost, as the shard recorded them.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RunnerClass {
    pub cpu: String,
    pub r_s: f64,
}

impl RunnerClass {
    /// Whether this class charges for subnormal arithmetic.
    pub fn charges(&self) -> bool {
        self.r_s > CHARGING_R_S
    }
}

/// The timing-only control run of a re-measured Sim stage, with subnormals
/// flushed in the simulation run: its step count and Sim time.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct FlushedControl {
    pub steps: u64,
    pub run_seconds: f64,
}

/// A plain Sim run of a model: its time and step count.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct PlainRun {
    pub run_seconds: f64,
    pub steps: u64,
}

/// How a Sim stage time is judged.
#[derive(Debug, Clone, PartialEq)]
pub enum SimVerdict {
    /// Within the plain budget, plainly or charge-free.
    Fits,
    /// Over the plain budget, charge-free too where a control ran: the stage
    /// counts as killed.
    Over,
    /// Over the plain budget on a charging class whose control did not decide
    /// it: never a pass.
    Inconclusive(String),
}

/// A same-run control: the flushed run, or why the re-measure has none.
pub type Control<'a> = Result<&'a FlushedControl, &'a str>;

/// The charge-free time of `plain`: `control`'s flushed time scaled to the
/// plain run's step count, or why the two are not the same run.
pub fn charge_free_seconds(plain: PlainRun, control: &FlushedControl) -> Result<f64, String> {
    let same_run =
        plain.steps > 0 && (control.steps as f64 / plain.steps as f64 - 1.0).abs() <= STEP_BAND;
    if !same_run {
        return Err(format!(
            "the flushed control took {} steps against the plain run's {}: outside the {}% band",
            control.steps,
            plain.steps,
            STEP_BAND * 100.0
        ));
    }
    if !(control.run_seconds.is_finite() && control.run_seconds > 0.0) {
        return Err(format!(
            "the flushed control's time {} s is not a positive time",
            control.run_seconds
        ));
    }
    Ok(control.run_seconds * plain.steps as f64 / control.steps as f64)
}

/// Judge a Sim stage of `plain` on a shard of `speed` against its plain
/// `budget`, on `runner`'s class with the run's flushed `control`.
pub fn judge_sim(
    plain: PlainRun,
    speed: f64,
    budget: f64,
    runner: Option<&RunnerClass>,
    control: Option<Control<'_>>,
) -> SimVerdict {
    if plain.run_seconds / speed <= budget {
        return SimVerdict::Fits;
    }
    let Some(runner) = runner.filter(|runner| runner.charges()) else {
        return SimVerdict::Over;
    };
    let control = match control {
        Some(Ok(control)) => control,
        Some(Err(why)) => {
            return SimVerdict::Inconclusive(format!(
                "{} charges x{:.0} for a subnormal multiply and the flushed control did not run: {why}",
                runner.cpu, runner.r_s
            ));
        }
        None => {
            return SimVerdict::Inconclusive(format!(
                "{} charges x{:.0} for a subnormal multiply and the run has no flushed control",
                runner.cpu, runner.r_s
            ));
        }
    };
    match charge_free_seconds(plain, control) {
        Ok(seconds) if seconds / speed <= budget => SimVerdict::Fits,
        Ok(_) => SimVerdict::Over,
        Err(why) => SimVerdict::Inconclusive(why),
    }
}

/// The factor a holding control shows the class slowed `plain` by: its time
/// over its charge-free one, when the control holds on a charging class.
/// Certification divides the Sim budget share by it, so a model is certified
/// on its charge-free time exactly when its stage was judged on it.
pub fn class_slowdown(
    plain: PlainRun,
    runner: Option<&RunnerClass>,
    control: Option<&FlushedControl>,
) -> Option<f64> {
    runner.filter(|runner| runner.charges())?;
    let seconds = charge_free_seconds(plain, control?).ok()?;
    (plain.run_seconds > seconds).then_some(plain.run_seconds / seconds)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn xeon() -> RunnerClass {
        RunnerClass {
            cpu: "Intel(R) Xeon(R) 6975P-C".to_string(),
            r_s: 245.0,
        }
    }

    fn epyc() -> RunnerClass {
        RunnerClass {
            cpu: "AMD EPYC 7763 64-Core Processor".to_string(),
            r_s: 1.0,
        }
    }

    /// Lightning on the Xeon: 109 s plain, 20 s flushed, about the same steps.
    fn lightning() -> (PlainRun, FlushedControl) {
        (
            PlainRun {
                run_seconds: 109.0,
                steps: 68_244,
            },
            FlushedControl {
                steps: 67_526,
                run_seconds: 20.0,
            },
        )
    }

    #[test]
    fn a_holding_control_passes_a_stage_on_its_charge_free_time() {
        let (plain, control) = lightning();
        assert_eq!(
            judge_sim(plain, 1.0, 47.0, Some(&xeon()), Some(Ok(&control))),
            SimVerdict::Fits
        );
        let scaled = charge_free_seconds(plain, &control).unwrap();
        assert!((scaled - 20.0 * 68_244.0 / 67_526.0).abs() < 1e-9);
        let slowdown = class_slowdown(plain, Some(&xeon()), Some(&control)).unwrap();
        assert!((slowdown - 109.0 / scaled).abs() < 1e-12);
    }

    /// A slowdown of rumoca shows in the flushed time as well: never passed.
    #[test]
    fn a_slowdown_that_shows_flushed_too_is_over() {
        let (plain, mut control) = lightning();
        control.run_seconds = 60.0;
        assert_eq!(
            judge_sim(plain, 1.0, 47.0, Some(&xeon()), Some(Ok(&control))),
            SimVerdict::Over
        );
        // The shard speed counts: the same flushed time fits on a slow shard.
        assert_eq!(
            judge_sim(plain, 1.5, 47.0, Some(&xeon()), Some(Ok(&control))),
            SimVerdict::Fits
        );
    }

    #[test]
    fn a_control_outside_the_step_band_is_inconclusive() {
        let (plain, mut control) = lightning();
        control.steps = 64_000;
        let verdict = judge_sim(plain, 1.0, 47.0, Some(&xeon()), Some(Ok(&control)));
        assert!(
            matches!(&verdict, SimVerdict::Inconclusive(why) if why.contains("outside the 5% band")),
            "{verdict:?}"
        );
        assert_eq!(class_slowdown(plain, Some(&xeon()), Some(&control)), None);
    }

    #[test]
    fn a_charging_class_without_a_control_is_inconclusive_never_a_pass() {
        let (plain, _) = lightning();
        for control in [None, Some(Err("the deadline passed"))] {
            let verdict = judge_sim(plain, 1.0, 47.0, Some(&xeon()), control);
            assert!(
                matches!(verdict, SimVerdict::Inconclusive(_)),
                "{verdict:?}"
            );
        }
    }

    /// A class that does not charge, or a shard with no recorded class, is
    /// judged as before: over the budget is over, whatever any control says.
    #[test]
    fn a_class_that_does_not_charge_is_judged_as_before() {
        let (plain, control) = lightning();
        for runner in [Some(epyc()), None] {
            assert_eq!(
                judge_sim(plain, 1.0, 47.0, runner.as_ref(), Some(Ok(&control))),
                SimVerdict::Over
            );
            assert_eq!(class_slowdown(plain, runner.as_ref(), Some(&control)), None);
        }
        let fast = PlainRun {
            run_seconds: 20.0,
            ..plain
        };
        assert_eq!(judge_sim(fast, 1.0, 47.0, None, None), SimVerdict::Fits);
    }
}
