//! Deferred-step yield admission for live observations.

use super::{
    DeferredCrossing, MeContinuousPoint, MeRootApplication, MeSessionError, MeSimulationSession,
    accepted_step_roundoff, try_filled,
};
use crate::fixed_step;
use crate::fmi_me::root::IndicatorDomain;

const LIVE_OBSERVATION_HORIZON_S: f64 = 1.0e6;

impl MeSimulationSession<'_, '_> {
    /// The natural lookahead of an open session is independent of poll cadence.
    /// A time-only step has no numerical state or error control. With monitored
    /// indicators, its lookahead needs only one interval of the checked scan.
    pub(super) fn deferred_observation_bound(&self) -> Result<f64, MeSessionError> {
        let start = self.host.time;
        if self.host.state_count != 0 || self.host.retained_indicators.is_empty() {
            return Ok(fixed_step::endpoint(start, LIVE_OBSERVATION_HORIZON_S));
        }

        let resolution = self.host.options.root_scan_resolution();
        let duration = resolution.min(LIVE_OBSERVATION_HORIZON_S);
        let end = fixed_step::endpoint(start, duration);
        if fixed_step::duration(start, end) <= accepted_step_roundoff(start, duration) {
            return Err(MeSessionError::RootScanUnrepresentable {
                start,
                end,
                resolution,
            });
        }
        Ok(end)
    }
}

/// What a deferred step does at a live yield.
pub(super) enum YieldDecision {
    /// Serve the yield from the step's continuous extension; nothing commits.
    Serve,
    /// Commit the step with the root it located, then snap the yield.
    Commit,
    /// Commit the step with its root applied exactly at the yield.
    CommitAt(MeRootApplication),
}

impl DeferredCrossing {
    /// Whether `time` lies strictly inside this step. A yield within roundoff
    /// of the step end coincides with it, as in the master loop: the step is
    /// committed (with any event there) and the yield is snapped.
    fn holds(&self, time: f64) -> bool {
        let start = self.step.previous().time();
        let end = self.step.accepted().time();
        let roundoff = accepted_step_roundoff(end, fixed_step::duration(start, end));
        fixed_step::duration(start, time) > -roundoff && fixed_step::duration(time, end) > roundoff
    }
}

impl MeSimulationSession<'_, '_> {
    /// Whether `crossing` serves the live yield `time`, or commits first.
    ///
    /// A located root applies at most one location tolerance after its
    /// crossing. When the yield lies in its window (after its left point, up
    /// to its application) or within roundoff before its application, the
    /// crossing may be before, at or after the yield, and the application time
    /// cannot tell: a tolerance after an exact switch at the yield, or within
    /// roundoff after the yield of a switch past it, looks the same. The
    /// indicators at the yield can, since each carries the sign of its exact
    /// domain there. If a changed indicator has already entered its new domain
    /// at the yield, the root applies at the yield; otherwise it is after the
    /// yield, which is served. Any other yield keeps the roundoff decision.
    pub(super) fn decide_yield(
        &self,
        crossing: &DeferredCrossing,
        time: f64,
    ) -> Result<YieldDecision, MeSessionError> {
        if !crossing.holds(time) {
            return Ok(YieldDecision::Commit);
        }
        let Some(root) = crossing.located.as_ref() else {
            return Ok(YieldDecision::Serve);
        };
        let (left, application) = (root.left(), root.application());
        let start = crossing.step.previous().time();
        let end = crossing.step.accepted().time();
        let roundoff = accepted_step_roundoff(end, fixed_step::duration(start, end));
        let after = fixed_step::duration(time, application.time());
        let ambiguous =
            (0.0..=roundoff).contains(&after) || (left.time() < time && time <= application.time());
        if !ambiguous {
            return Ok(if after > roundoff {
                YieldDecision::Serve
            } else {
                YieldDecision::Commit
            });
        }
        let boundary = self.host.next_event_time;
        let anchor = self.host.anchor();
        let left_indicators = anchor.indicators_at(left.time(), boundary, left.states())?;
        let mut states = try_filled(self.host.state_count, 0.0, "yield root decision")?;
        self.sample_states(time, &mut states)?;
        let at_yield = anchor.indicators_at(time, boundary, &states)?;
        let entered = root.changed_indicators().iter().any(|&index| {
            IndicatorDomain::of(left_indicators[index]) != IndicatorDomain::of(at_yield[index])
        });
        if !entered {
            return Ok(YieldDecision::Serve);
        }
        if left.time() >= time {
            // The bracket's left point is past the yield, before the crossing:
            // its domains are the ones before the switch, so the yield, where
            // they have changed, cannot be earlier. Keep the located root.
            return Ok(YieldDecision::Commit);
        }
        let point = MeContinuousPoint::new(time, states, self.host.state_count)?;
        Ok(YieldDecision::CommitAt(MeRootApplication::new(
            left.clone(),
            point,
            left_indicators,
            at_yield,
        )?))
    }
}

impl MeSimulationSession<'_, '_> {
    /// The coordinate an output read observes when the caller does not stand
    /// on the accepted point: a deferred live yield, else a snapped one.
    pub(super) fn off_point_observation(&self) -> Option<(f64, &[f64])> {
        match (&self.deferred, self.snapped_yield) {
            (Some(deferred), _) => {
                Some((deferred.observed_time, deferred.observed_states.as_slice()))
            }
            (None, Some(snapped)) => Some((snapped, self.host.states.as_slice())),
            (None, None) => None,
        }
    }
}
