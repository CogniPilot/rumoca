//! How a generated Co-Simulation component advances one communication step
//! (SPEC_0044 ME-LSW-001).
//!
//! The component owns the default step plan. An export target can opt into
//! a different adaptive pair or a fixed step for the shared C executor used
//! by FMI 2, FMI 3 and fmi-ls-wasm-kernel.
//!
//! # References
//!
//! The method is the embedded pair of J. R. Dormand and P. J. Prince, "A
//! family of embedded Runge-Kutta formulae", Journal of Computational and
//! Applied Mathematics 6(1):19-26, 1980, the tableau used by
//! `Rumoca.DifferentialEquations.DormandPrince`. The step-size controller is the elementary
//! one of E. Hairer, S. P. Norsett and G. Wanner, "Solving Ordinary
//! Differential Equations I: Nonstiff Problems", 2nd rev. ed., Springer 1993,
//! section II.4 (equations II.4.12 and II.4.13), with the same constants.

use super::co_simulation_accuracy::AdaptiveMethod;
use super::fixed_step_tableau::{HEUN_PREDICTOR, HEUN_UPDATE};
use serde::Serialize;

/// The explicit integration method of a Co-Simulation substep.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub enum CoSimulationMethod {
    /// Dormand-Prince 5(4): the fifth-order solution advances, the embedded
    /// fourth-order solution estimates the local error, and the last stage is
    /// the next substep's first (first same as last).
    DormandPrince54,
    /// Bogacki-Shampine 3(2), also first same as last.
    BogackiShampine32,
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
    /// No substeps: a component without continuous states has nothing to
    /// integrate, so each interval between event boundaries advances time to
    /// its end and settles the algebraic values and assertions there once.
    Stateless,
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
    /// Negative reciprocal of the local error estimate's order in the step.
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
    adaptive_step: Option<AdaptiveStepPlan>,
    #[serde(skip_serializing_if = "Option::is_none")]
    fixed_step: Option<HeunStepPlan>,
}

/// How an interval that ends at a time event reaches the end of the root
/// location window one location tolerance past it, where a state root the
/// substep integrator reaches a rounding short of the instant joins the time
/// event's iteration (SPEC_0044 ME-EVENT-004).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
enum TimeEventWindowProbe {
    /// The accepted endpoint advanced along its derivative over the window:
    /// one derivative evaluation, then the settle a substep end runs. The
    /// window is the interval roundoff, so the tangent's error is of the order
    /// of the window squared; a substep from the interval entry reaches the
    /// window end only to within the step tolerance.
    EndpointTangent,
}

/// An embedded explicit Runge-Kutta pair with first same as last. The first
/// derivative is at the step start. The issued rows include the final blend
/// that advances the state, with its derivative available to the lower blend.
#[derive(Clone, Copy, Debug, PartialEq, Serialize)]
struct AdaptiveStepPlan {
    stage_weights: &'static [&'static [f64]],
    stage_times: &'static [f64],
    error_estimate_weights: &'static [f64],
    first_end_stage: usize,
    window_probe: TimeEventWindowProbe,
}

impl AdaptiveStepPlan {
    const DORMAND_PRINCE: Self = Self::construct(
        &[
            &[1.0 / 5.0],
            &[3.0 / 40.0, 9.0 / 40.0],
            &[44.0 / 45.0, -56.0 / 15.0, 32.0 / 9.0],
            &[
                19372.0 / 6561.0,
                -25360.0 / 2187.0,
                64448.0 / 6561.0,
                -212.0 / 729.0,
            ],
            &[
                9017.0 / 3168.0,
                -355.0 / 33.0,
                46732.0 / 5247.0,
                49.0 / 176.0,
                -5103.0 / 18656.0,
            ],
            &[
                35.0 / 384.0,
                0.0,
                500.0 / 1113.0,
                125.0 / 192.0,
                -2187.0 / 6784.0,
                11.0 / 84.0,
            ],
        ],
        &[1.0 / 5.0, 3.0 / 10.0, 4.0 / 5.0, 8.0 / 9.0, 1.0, 1.0],
        &[
            5179.0 / 57600.0,
            0.0,
            7571.0 / 16695.0,
            393.0 / 640.0,
            -92097.0 / 339200.0,
            187.0 / 2100.0,
            1.0 / 40.0,
        ],
    );

    // P. Bogacki and L. F. Shampine, "A 3(2) pair of Runge-Kutta formulas",
    // Applied Mathematics Letters 2(4):321–325, 1989.
    const BOGACKI_SHAMPINE: Self = Self::construct(
        &[&[0.5], &[0.0, 0.75], &[2.0 / 9.0, 1.0 / 3.0, 4.0 / 9.0]],
        &[0.5, 0.75, 1.0],
        &[7.0 / 24.0, 0.25, 1.0 / 3.0, 0.125],
    );

    const fn construct(
        stage_weights: &'static [&'static [f64]],
        stage_times: &'static [f64],
        error_estimate_weights: &'static [f64],
    ) -> Self {
        let count = stage_weights.len();
        assert!(count > 0 && stage_times.len() == count);
        assert!(error_estimate_weights.len() == count + 1);
        let mut first_end_stage = count;
        let mut stage = 0;
        while stage < count {
            assert!(stage_weights[stage].len() == stage + 1);
            let time = stage_times[stage];
            assert!(time > 0.0 && time <= 1.0);
            if time == 1.0 && first_end_stage == count {
                first_end_stage = stage;
            }
            assert!(stage < first_end_stage || time == 1.0);
            stage += 1;
        }
        assert!(first_end_stage < count);
        Self {
            stage_weights,
            stage_times,
            error_estimate_weights,
            first_end_stage,
            window_probe: TimeEventWindowProbe::EndpointTangent,
        }
    }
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
        self.adaptive_step.is_some()
    }

    pub(super) fn with_accuracy(mut self, accuracy: super::CoSimulationAccuracy) -> Self {
        if let Some(AdaptiveMethod::BogackiShampine32) = accuracy.adaptive_method() {
            self.method = CoSimulationMethod::BogackiShampine32;
            self.adaptive_step = Some(AdaptiveStepPlan::BOGACKI_SHAMPINE);
            self.controller.exponent = -1.0 / 3.0;
        }
        if let Some(tolerance) = accuracy.integration_tolerance() {
            self.controller.default_tolerance = tolerance;
        }
        self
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
        adaptive_step: Some(AdaptiveStepPlan::DORMAND_PRINCE),
        fixed_step: None,
    };

    /// The plan of a component without continuous states.
    pub(super) const fn stateless() -> Self {
        Self {
            substep: CoSimulationSubstep::Stateless,
            adaptive_step: None,
            fixed_step: None,
            ..Self::STANDARD
        }
    }

    pub(super) const fn fixed_step(max_step: FixedCoSimulationStep) -> Self {
        Self {
            method: CoSimulationMethod::Heun,
            substep: CoSimulationSubstep::FixedMaximum,
            adaptive_step: None,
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
        assert_eq!(plan["method"], "DormandPrince54");
        assert_eq!(plan["substep"], "ErrorControlled");
        assert_eq!(plan["adaptive_step"]["first_end_stage"], 4);
        assert_eq!(plan["adaptive_step"]["window_probe"], "EndpointTangent");
        assert_eq!(
            plan["controller"],
            serde_json::json!({
                "default_tolerance": 1.0e-6,
                "safety": 0.9,
                "exponent": -0.2,
                "min_factor": 0.2,
                "max_factor": 5.0,
                "max_substeps": 100_000,
            })
        );
    }

    /// The step rules below integrate states; the model's state count, not
    /// its rows, is what selects them over the stateless step.
    fn stateful_component() -> super::super::FmiComponent {
        let (mut model, input) =
            super::super::tests::max_step_duration_local::delay_bearing_model_with_one_state();
        model.problem.events.delays = crate::SolveDelayPartition::default();
        super::super::FmiComponent::construct(model, vec![input]).expect("stateful component")
    }

    /// A component without continuous states has nothing to integrate: its
    /// step is the stateless plan whatever step rule the target selects.
    #[test]
    fn a_component_without_states_takes_the_stateless_step() {
        let component = super::super::FmiComponent::construct(crate::SolveModel::default(), vec![])
            .expect("empty component");
        let c_view = component.into_codegen_view().try_c().expect("C view");
        let step = FixedCoSimulationStep::try_from(0.025).unwrap();
        let view = c_view.with_fixed_co_simulation_step(Some(step));
        let plan = serde_json::to_value(&view).unwrap()["co_simulation"].clone();
        assert_eq!(plan["substep"], "Stateless");
        assert!(
            plan.get("fixed_step")
                .is_none_or(serde_json::Value::is_null)
        );
        assert!(
            plan.get("adaptive_step")
                .is_none_or(serde_json::Value::is_null)
        );
    }

    #[test]
    fn the_c_view_serializes_the_selected_step_rule() {
        let component = stateful_component();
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

    #[test]
    fn the_c_view_applies_the_target_adaptive_method_and_tolerance() {
        let component = stateful_component();
        let accuracy = serde_json::from_value(serde_json::json!({
            "adaptive_method": "bogacki_shampine32",
            "integration_tolerance": 1e-5,
        }))
        .expect("accuracy settings");
        let view = component
            .into_codegen_view()
            .try_c()
            .expect("C view")
            .with_co_simulation_accuracy(accuracy);

        let serialized = serde_json::to_value(&view).expect("serialize C view");
        let plan = &serialized["co_simulation"];
        assert_eq!(plan["method"], "BogackiShampine32");
        assert_eq!(plan["substep"], "ErrorControlled");
        assert_eq!(plan["controller"]["default_tolerance"], 1e-5);
        assert_eq!(plan["adaptive_step"]["first_end_stage"], 2);
        assert!(view.has_endpoint_derivative());
    }

    #[test]
    fn adaptive_plan_records_the_first_stage_at_the_endpoint() {
        let pair = AdaptiveStepPlan::DORMAND_PRINCE;
        let plan = AdaptiveStepPlan::construct(
            pair.stage_weights,
            pair.stage_times,
            pair.error_estimate_weights,
        );

        assert_eq!(plan.first_end_stage, 4);
        assert_eq!(plan.stage_times[plan.first_end_stage..], [1.0, 1.0]);
    }

    #[test]
    #[should_panic(expected = "stage < first_end_stage || time == 1.0")]
    fn adaptive_plan_rejects_an_interior_stage_after_the_endpoint() {
        let pair = AdaptiveStepPlan::BOGACKI_SHAMPINE;
        AdaptiveStepPlan::construct(
            pair.stage_weights,
            &[1.0, 0.75, 1.0],
            pair.error_estimate_weights,
        );
    }

    #[test]
    fn a_target_can_set_the_adaptive_default_tolerance() {
        let accuracy =
            serde_json::from_value(serde_json::json!({"integration_tolerance": 1e-5})).unwrap();
        let plan = CoSimulationStepPlan::STANDARD.with_accuracy(accuracy);
        assert_eq!(plan.default_tolerance(), 1e-5);
        assert_eq!(plan.method, CoSimulationMethod::DormandPrince54);
    }

    #[test]
    fn a_target_can_select_the_embedded_three_two_pair() {
        let accuracy =
            serde_json::from_value(serde_json::json!({"adaptive_method": "bogacki_shampine32"}))
                .unwrap();
        let plan = CoSimulationStepPlan::STANDARD.with_accuracy(accuracy);
        assert_eq!(plan.method, CoSimulationMethod::BogackiShampine32);
        assert_eq!(plan.controller.exponent, -1.0 / 3.0);
        let pair = plan.adaptive_step.unwrap();
        assert_eq!(pair.stage_times, [0.5, 0.75, 1.0]);
        assert_eq!(pair.first_end_stage, 2);
    }
}
