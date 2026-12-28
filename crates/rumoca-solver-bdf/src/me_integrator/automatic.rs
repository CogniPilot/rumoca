//! Selection inside the implicit-capable plugin. A fresh component
//! linearization may start an explicit phase. A rejected trajectory never can.

#[cfg(test)]
mod tests;

use super::{
    Active, MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeIntegrationError,
    MeNumericalSetup, MeStepCandidate, MeWorkCounts, Method,
};
use rumoca_solver_rk45::ExplicitPhase;

pub(super) enum Choice {
    Fixed,
    Assess,
    Adaptive(Box<Phases>),
}

pub(super) struct Phases {
    pub(super) explicit: ExplicitPhase,
    advancing_explicitly: bool,
}

impl Choice {
    pub(super) fn initialize(
        &mut self,
        setup: &MeNumericalSetup,
        point: &MeContinuousPoint,
        source: &MeDerivativeHandle,
        method: &mut Method,
    ) -> Result<(), MeIntegrationError> {
        match self {
            Self::Fixed => {}
            Self::Assess => {
                // Keep an initially fast mode on BDF. A linearization just after
                // an event may momentarily cease to show that mode.
                *self = match method.explicit_seed() {
                    None => Self::Fixed,
                    Some(rate) => Self::Adaptive(Box::new(Phases {
                        explicit: ExplicitPhase::start(setup, point, source, rate)?,
                        advancing_explicitly: true,
                    })),
                };
            }
            Self::Adaptive(phases) => {
                let rate = method.explicit_seed();
                if let Some(rate) = rate {
                    phases.explicit.restart(point, source, rate)?;
                } else {
                    phases.explicit.truncate_reset(point)?;
                }
                phases.advancing_explicitly = rate.is_some();
            }
        }
        Ok(())
    }

    pub(super) fn explicit_mut(&mut self) -> Option<&mut Phases> {
        match self {
            Self::Adaptive(phases) if phases.advancing_explicitly => Some(phases),
            _ => None,
        }
    }

    pub(super) fn explicit(&self) -> Option<&ExplicitPhase> {
        match self {
            Self::Adaptive(phases) if phases.advancing_explicitly => Some(&phases.explicit),
            _ => None,
        }
    }
}

impl Phases {
    pub(super) fn advance(
        &mut self,
        active: &mut Active,
        counts: &mut MeWorkCounts,
        request: &MeAdvanceRequest,
        setup: &MeNumericalSetup,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let point = request.current();
        let Some(rate) = self.explicit.handoff_rate(point) else {
            return self.explicit.advance(request, &active.source, counts);
        };
        // The host has accepted the explicit endpoint. Its last stage is
        // the initial slope for a fresh first-order history, even after
        // many steps with different inputs to the old chord iteration.
        active
            .method
            .resume_implicit(point.time(), point.states(), setup.state_nominals(), rate);
        let candidate = active.advance_implicit(counts, request)?;
        self.advancing_explicitly = false;
        Ok(candidate)
    }
}
