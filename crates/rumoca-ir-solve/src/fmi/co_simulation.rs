//! How a generated Co-Simulation component advances one communication step
//! (SPEC_0044 ME-LSW-001).
//!
//! The component owns the default step plan. An export target can opt into
//! a fixed step for the shared C executor used by FMI 2, FMI 3 and fmi-ls-wasm.
//!
//! # References
//!
//! The method is the embedded pair of J. R. Dormand and P. J. Prince, "A
//! family of embedded Runge-Kutta formulae", Journal of Computational and
//! Applied Mathematics 6(1):19-26, 1980, the tableau `rumoca-solver-rk45`
//! integrates Model Exchange with. The step-size controller is the elementary
//! one of E. Hairer, S. P. Norsett and G. Wanner, "Solving Ordinary
//! Differential Equations I: Nonstiff Problems", 2nd rev. ed., Springer 1993,
//! section II.4 (equations II.4.12 and II.4.13), with the same constants.

use super::fixed_step_tableau::{HEUN_PREDICTOR, HEUN_UPDATE};
use serde::Serialize;

/// The explicit integration method of a Co-Simulation substep.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub enum CoSimulationMethod {
    /// Dormand-Prince 5(4): the fifth-order solution advances, the embedded
    /// fourth-order solution estimates the local error, and the last stage is
    /// the next substep's first (first same as last).
    DormandPrince54,
    /// The explicit two-stage, second-order trapezoidal rule.
    Heun,
}

/// How a communication step is divided into substeps.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub enum CoSimulationSubstep {
    /// Adaptive substeps whose local error estimate stays within the
    /// component tolerance, the last one ending exactly at the communication
    /// point; a step the controller cannot complete within its budget is
    /// discarded and rolled back.
    ErrorControlled,
    /// Substeps bounded by a declared duration in seconds and shortened at
    /// communication points and event boundaries.
    FixedMaximum,
}

/// An explicitly selected finite, positive maximum substep in seconds.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, serde::Deserialize)]
#[serde(try_from = "f64")]
pub struct FixedCoSimulationStep(f64);

#[derive(Debug, thiserror::Error)]
#[error("fixed Co-Simulation substep duration must be finite and positive")]
pub struct FixedCoSimulationStepError;

impl TryFrom<f64> for FixedCoSimulationStep {
    type Error = FixedCoSimulationStepError;

    fn try_from(seconds: f64) -> Result<Self, Self::Error> {
        if seconds.is_finite() && seconds > 0.0 {
            Ok(Self(seconds))
        } else {
            Err(FixedCoSimulationStepError)
        }
    }
}

/// The step-size controller of an error-controlled substep rule.
#[derive(Clone, Copy, Debug, PartialEq, Serialize)]
pub struct CoSimulationController {
    /// Relative and absolute tolerance of the local error when the importer
    /// defines none (the FMI setup tolerance replaces it otherwise); equal to
    /// the native simulation's default tolerance.
    default_tolerance: f64,
    /// `safety` of `factor = safety * err^exponent`.
    safety: f64,
    /// `-1 / (p - 1)` for the fifth-order pair.
    exponent: f64,
    /// Smallest and largest factor one substep may change the step size by.
    min_factor: f64,
    max_factor: f64,
    /// Attempted substeps one communication step may take before it is
    /// discarded.
    max_substeps: u64,
}

/// The Co-Simulation step rule of one FMI component.
#[derive(Clone, Copy, Debug, PartialEq, Serialize)]
pub struct CoSimulationStepPlan {
    method: CoSimulationMethod,
    substep: CoSimulationSubstep,
    controller: CoSimulationController,
    #[serde(skip_serializing_if = "Option::is_none")]
    fixed_step: Option<HeunStepPlan>,
}

/// The two issued Heun folds and the maximum duration of their substep.
#[derive(Clone, Copy, Debug, PartialEq, Serialize)]
struct HeunStepPlan {
    max_step_seconds: FixedCoSimulationStep,
    predictor_weight: f64,
    update_weights: [f64; 2],
}

impl CoSimulationStepPlan {
    pub(super) const fn has_endpoint_derivative(&self) -> bool {
        matches!(self.method, CoSimulationMethod::DormandPrince54)
    }

    #[must_use]
    pub const fn default_tolerance(&self) -> f64 {
        self.controller.default_tolerance
    }
    /// The plan every component is constructed with. The accuracy of a
    /// communication step follows the component tolerance, not the importer's
    /// communication step size, so a stiff block the importer steps coarsely
    /// takes as many substeps as its fastest mode needs.
    pub const STANDARD: Self = Self {
        method: CoSimulationMethod::DormandPrince54,
        substep: CoSimulationSubstep::ErrorControlled,
        controller: CoSimulationController {
            default_tolerance: 1.0e-6,
            safety: 0.9,
            exponent: -0.2,
            min_factor: 0.2,
            max_factor: 5.0,
            max_substeps: 100_000,
        },
        fixed_step: None,
    };

    pub(super) const fn fixed_step(max_step: FixedCoSimulationStep) -> Self {
        Self {
            method: CoSimulationMethod::Heun,
            substep: CoSimulationSubstep::FixedMaximum,
            fixed_step: Some(HeunStepPlan {
                max_step_seconds: max_step,
                predictor_weight: HEUN_PREDICTOR[0],
                update_weights: HEUN_UPDATE,
            }),
            ..Self::STANDARD
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Templates select their substep integrator and read its controller by
    /// these names, so the serialized plan is part of the rendering contract.
    #[test]
    fn the_standard_plan_serializes_the_names_templates_read() {
        let plan = serde_json::to_value(CoSimulationStepPlan::STANDARD).expect("serializes");
        assert_eq!(
            plan,
            serde_json::json!({
                "method": "DormandPrince54",
                "substep": "ErrorControlled",
                "controller": {
                    "default_tolerance": 1.0e-6,
                    "safety": 0.9,
                    "exponent": -0.2,
                    "min_factor": 0.2,
                    "max_factor": 5.0,
                    "max_substeps": 100_000,
                },
            })
        );
    }

    #[test]
    fn the_c_view_serializes_the_selected_step_rule() {
        let component = super::super::FmiComponent::construct(crate::SolveModel::default(), vec![])
            .expect("empty component");
        let c_view = component.into_codegen_view().try_c().expect("C view");
        let standard = serde_json::to_value(CoSimulationStepPlan::STANDARD).unwrap();
        let step = FixedCoSimulationStep::try_from(0.025).unwrap();
        let view = c_view.with_fixed_co_simulation_step(Some(step));
        let fixed = serde_json::to_value(&view).unwrap();
        assert_eq!(
            fixed["co_simulation"],
            serde_json::json!({
                "method": "Heun",
                "substep": "FixedMaximum",
                "controller": standard["controller"],
                "fixed_step": {
                    "max_step_seconds": 0.025,
                    "predictor_weight": 1.0,
                    "update_weights": [0.5, 0.5],
                },
            })
        );

        let view = view.with_fixed_co_simulation_step(None);
        assert_eq!(
            serde_json::to_value(view).unwrap()["co_simulation"],
            standard
        );
    }
}
