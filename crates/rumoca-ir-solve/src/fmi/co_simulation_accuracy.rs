//! Checked numerical settings for a generated Co-Simulation component.

use serde::Deserialize;

#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum AdaptiveMethod {
    DormandPrince54,
    BogackiShampine32,
}

#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(try_from = "f64")]
struct PositiveFinite(f64);

impl TryFrom<f64> for PositiveFinite {
    type Error = &'static str;

    fn try_from(value: f64) -> Result<Self, Self::Error> {
        if value.is_finite() && value > 0.0 {
            Ok(Self(value))
        } else {
            Err("Co-Simulation accuracy settings must be finite and positive")
        }
    }
}

/// Optional numerical settings for a generated C Co-Simulation profile.
#[derive(Clone, Copy, Debug, Default, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CoSimulationAccuracy {
    adaptive_method: Option<AdaptiveMethod>,
    integration_tolerance: Option<PositiveFinite>,
    max_root_scan_seconds: Option<PositiveFinite>,
    root_refinement_seconds: Option<PositiveFinite>,
}

impl CoSimulationAccuracy {
    pub(super) fn adaptive_method(self) -> Option<AdaptiveMethod> {
        self.adaptive_method
    }

    pub(super) fn integration_tolerance(self) -> Option<f64> {
        self.integration_tolerance.map(|value| value.0)
    }

    pub(super) fn max_root_scan_seconds(self) -> Option<f64> {
        self.max_root_scan_seconds.map(|value| value.0)
    }

    pub(super) fn root_refinement_seconds(self) -> Option<f64> {
        self.root_refinement_seconds.map(|value| value.0)
    }
}
