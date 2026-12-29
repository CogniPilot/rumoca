// Generated from Rumoca.DifferentialEquations.EmbeddedMethods.Catalogue by numerics_codegen.

use super::{AdaptiveStepPlan, CoSimulationController, CoSimulationStepPlan, CoSimulationSubstep};

/// Integration method issued for an FMI Co-Simulation component.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
pub enum CoSimulationMethod {
    DormandPrince54,
    BogackiShampine32,
    Heun,
}

#[derive(Clone, Copy, Debug, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum AdaptiveMethod {
    DormandPrince54,
    BogackiShampine32,
}

impl AdaptiveMethod {
    pub(super) const fn plan(self) -> CoSimulationStepPlan {
        match self {
            Self::DormandPrince54 => DORMANDPRINCE54,
            Self::BogackiShampine32 => BOGACKISHAMPINE32,
        }
    }
}

const DORMANDPRINCE54: CoSimulationStepPlan = CoSimulationStepPlan {
    method: CoSimulationMethod::DormandPrince54,
    substep: CoSimulationSubstep::ErrorControlled,
    controller: CoSimulationController {
        default_tolerance: 0.000001,
        safety: 0.9,
        exponent: -0.2,
        min_factor: 0.2,
        max_factor: 5.0,
        max_substeps: 100000,
    },
    adaptive_step: Some(AdaptiveStepPlan::construct(
        &[&[0.2], &[0.075, 0.225], &[0.9777777777777777, -3.7333333333333334, 3.5555555555555554], &[2.9525986892242035, -11.595793324188385, 9.822892851699436, -0.2908093278463649], &[2.8462752525252526, -10.757575757575758, 8.906422717743473, 0.2784090909090909, -0.2735313036020583], &[0.09114583333333333, 0.0, 0.44923629829290207, 0.6510416666666666, -0.322376179245283, 0.13095238095238096]],
        &[0.2, 0.3, 0.8, 0.8888888888888888, 1.0, 1.0],
        &[0.08991319444444444, 0.0, 0.4534890685834082, 0.6140625, -0.2715123820754717, 0.08904761904761904, 0.025],
    )),
    fixed_step: None,
};

pub(super) const DEFAULT: CoSimulationStepPlan = DORMANDPRINCE54;

const BOGACKISHAMPINE32: CoSimulationStepPlan = CoSimulationStepPlan {
    method: CoSimulationMethod::BogackiShampine32,
    substep: CoSimulationSubstep::ErrorControlled,
    controller: CoSimulationController {
        default_tolerance: 0.000001,
        safety: 0.9,
        exponent: -0.3333333333333333,
        min_factor: 0.2,
        max_factor: 5.0,
        max_substeps: 100000,
    },
    adaptive_step: Some(AdaptiveStepPlan::construct(
        &[&[0.5], &[0.0, 0.75], &[0.2222222222222222, 0.3333333333333333, 0.4444444444444444]],
        &[0.5, 0.75, 1.0],
        &[0.2916666666666667, 0.25, 0.3333333333333333, 0.125],
    )),
    fixed_step: None,
};
