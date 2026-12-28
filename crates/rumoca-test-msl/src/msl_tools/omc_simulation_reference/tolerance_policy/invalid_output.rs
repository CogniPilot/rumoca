//! OMC can report success after producing only the initial point or
//! writing nonfinite samples. Require both the output and its diagnostic.

use super::super::{diagnostics::diagnostic, trace_store::TraceStore};
use super::{Integration, SimModelResult, Target};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(in super::super) enum Defect {
    NonfiniteChannel,
    NoTimeAdvance,
}

impl Defect {
    pub(super) fn admits(self, integration: Option<Integration>, tolerance: Option<f64>) -> bool {
        (integration.is_none() && tolerance.is_none())
            || (self == Self::NoTimeAdvance && integration == Some(Integration::Gbode))
    }

    pub(super) fn implicated(
        self,
        result: &SimModelResult,
        timed: &TraceStore,
        target: &Target,
    ) -> Result<bool> {
        ensure!(
            timed.model_name.as_ref() == Some(&target.model_name),
            "timed OMC trajectory belongs to another model"
        );
        let signal = timed.project(std::slice::from_ref(&target.channel))?;
        let samples = signal.data.first().context("missing OMC signal")?;
        ensure!(!samples.is_empty(), "empty timed OMC signal");
        let settings = result
            .omc_settings
            .as_ref()
            .context("missing OMC settings")?;
        let (start, stop) = settings
            .start_time
            .zip(settings.stop_time)
            .context("missing horizon")?;
        ensure!(
            start < stop && start.is_finite() && stop.is_finite(),
            "invalid OMC horizon"
        );
        let broken = match self {
            Self::NonfiniteChannel => samples.iter().any(|x| x.is_none_or(|v| !v.is_finite())),
            Self::NoTimeAdvance => timed.times.iter().all(|&t| t == start),
        };
        if !broken {
            // A changed failure mode is not proof that a new OMC build
            // repaired the trajectory. Only a complete run can retire it.
            timed.check_finite_grid(settings)?;
            return Ok(false);
        }
        let log = result
            .omc_diagnostics
            .as_deref()
            .context("missing OMC diagnostics")?;
        ensure!(
            log.lines()
                .any(|line| self.matches(line, &target.channel, start)),
            "no matching OMC diagnostic for the invalid trajectory"
        );
        Ok(true)
    }

    fn matches(self, line: &str, channel: &str, start: f64) -> bool {
        let Some((label, level, text)) = diagnostic(line) else {
            return false;
        };
        match self {
            Self::NoTimeAdvance => {
                label == "LOG_ASSERT"
                    && level == "debug"
                    && text
                        .strip_prefix("division by zero at time ")
                        .and_then(|failure| {
                            failure.split_once(", (a=0) / (b=0), where divisor b expression is: ")
                        })
                        .is_some_and(|(time, name)| {
                            time.parse::<f64>() == Ok(start) && name == channel
                        })
            }
            Self::NonfiniteChannel => {
                label.is_empty()
                    && level.is_empty()
                    && text.contains("Variable violating min constraint:")
                    && text
                        .strip_suffix(", has value: nan\"")
                        .and_then(|value| value.rsplit_once(" <= "))
                        .is_some_and(|(_, name)| name == channel)
            }
        }
    }
}
