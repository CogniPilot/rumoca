//! Shared schema marker and scalar validation for authored scenarios.

use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ScenarioTask {
    #[default]
    Simulate,
    Codegen,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RumocaTaskMarker {
    #[serde(deserialize_with = "RumocaTaskMarker::decode_version")]
    pub version: String,
    pub task: ScenarioTask,
}

impl Default for RumocaTaskMarker {
    fn default() -> Self {
        Self::new(ScenarioTask::Simulate)
    }
}

impl RumocaTaskMarker {
    pub const CURRENT_VERSION: &'static str = "1";

    /// Only creation chooses a version. Authored input requires both fields.
    pub fn new(task: ScenarioTask) -> Self {
        Self {
            version: Self::CURRENT_VERSION.into(),
            task,
        }
    }

    fn decode_version<'de, D: serde::Deserializer<'de>>(de: D) -> Result<String, D::Error> {
        let version = String::deserialize(de)?;
        Self::check_version(&version).map_err(serde::de::Error::custom)?;
        Ok(version)
    }

    fn check_version(version: &str) -> Result<(), String> {
        if version != Self::CURRENT_VERSION {
            return Err(format!("unsupported Rumoca scenario version '{version}'"));
        }
        Ok(())
    }

    pub fn validate(&self) -> Result<(), String> {
        Self::check_version(&self.version)
    }
}

pub fn validate_scenario_sim_numbers(
    t_end: Option<f64>,
    dt: Option<f64>,
    atol: Option<f64>,
    rtol: Option<f64>,
) -> Result<(), String> {
    for (name, value) in [("dt", dt), ("t_end", t_end), ("atol", atol), ("rtol", rtol)] {
        if value.is_some_and(|value| !value.is_finite() || value <= 0.0) {
            return Err(format!("[sim] {name} must be a positive finite number"));
        }
    }
    Ok(())
}
