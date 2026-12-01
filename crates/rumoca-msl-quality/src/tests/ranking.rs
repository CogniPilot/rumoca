//! The ranking band: a model's error is ranked only when it leaves a band
//! around the error it was last ranked at.
//!
//! The ratchet listed a model as risen whenever `after > before`, on the
//! premise that unchanged accuracy is bit-equal. A change that alters
//! arithmetic in the last bit breaks the premise: #823 (a converged block
//! applies its Newton step) raised 15 models' errors, and the models that
//! amplify a last-bit change (switching, tanks, machines, six-body gravity)
//! by up to 22%.

use super::*;

fn scored(error: f64) -> ModelState {
    ModelState {
        mean_channel_bounded_l1: Some(error),
        ..simulated(BandLabel::High, 10)
    }
}

fn risen(before: f64, after: f64) -> bool {
    let before = ModelStates::from([("M".to_string(), scored(before))]);
    let after = ModelStates::from([("M".to_string(), scored(after))]);
    accuracy_change(&before, &after).is_some()
}

/// Every rise the gate listed on #825 (head 9d537a8a7) and #822 (head
/// c05424fcc): model, baseline error, run error.
const RECORDED_RISES: &[(&str, f64, f64)] = &[
    (
        "Electrical.Analog.Examples.HeatingMOSInverter",
        4.212628598373416e-5,
        4.212628609771523e-5,
    ),
    (
        "Electrical.Analog.Examples.HeatingNPN_NORGate",
        1.753617534198389e-5,
        1.8706457847547185e-5,
    ),
    (
        "Electrical.Analog.Examples.HeatingPNP_NORGate",
        1.753617534261506e-5,
        1.8706457848178228e-5,
    ),
    (
        "Electrical.Analog.Examples.HeatingRectifier",
        3.431143014111367e-6,
        3.4312619311274786e-6,
    ),
    (
        "Electrical.Analog.Examples.ThyristorBehaviourTest",
        3.086546999060076e-3,
        3.086547265688409e-3,
    ),
    (
        "Electrical.Batteries.Examples.CCCV_Cell",
        1.945694216923346e-6,
        1.945694218480099e-6,
    ),
    (
        "Electrical.Machines.Examples.DCMachines.DCPM_Cooling",
        2.1494055470584686e-6,
        2.1494055476077136e-6,
    ),
    (
        "Electrical.Machines.Examples.DCMachines.DCPM_withLosses",
        5.658376779197728e-7,
        5.658377534901747e-7,
    ),
    (
        "Electrical.Machines.Examples.InductionMachines.IMC_DOL",
        1.3734262584979024e-3,
        1.3740423258914584e-3,
    ),
    (
        "Electrical.Machines.Examples.InductionMachines.IMC_Initialize",
        2.1168264908482672e-4,
        2.117045149980145e-4,
    ),
    (
        "Electrical.Machines.Examples.InductionMachines.IMC_YD",
        5.18743698672307e-3,
        5.187643738197132e-3,
    ),
    (
        "Electrical.Machines.Examples.SynchronousMachines.SMEE_DOL",
        2.038410666551268e-6,
        2.0384129694002597e-6,
    ),
    (
        "Electrical.Machines.Examples.SynchronousMachines.SMR_Inverter",
        3.5816368176037336e-7,
        3.581662222487866e-7,
    ),
    (
        "Electrical.PowerConverters.Examples.ACDC.RectifierBridge2Pulse.ThyristorBridge2Pulse_DC_Drive",
        8.094090115921001e-6,
        8.101018588575712e-6,
    ),
    (
        "Electrical.QuasiStatic.Polyphase.Examples.TestSensors",
        2.5376330990316894e-9,
        3.829567813179402e-9,
    ),
    (
        "Electrical.QuasiStatic.Polyphase.Examples.UnsymmetricalLoad",
        4.582080182995307e-12,
        1.9133886340058312e-11,
    ),
    (
        "Electrical.QuasiStatic.SinglePhase.Examples.ParallelResonance",
        1.1399595451783052e-11,
        1.2108307681551402e-11,
    ),
    (
        "Fluid.Examples.AST_BatchPlant.Test.OneTank",
        1.2708241589729176e-2,
        1.2793054090643033e-2,
    ),
    (
        "Fluid.Examples.AST_BatchPlant.Test.TwoTanks",
        1.1487707681880914e-1,
        1.1487707705562136e-1,
    ),
    (
        "Fluid.Examples.Tanks.EmptyTanks",
        3.4285372778675794e-3,
        3.428537301862099e-3,
    ),
    (
        "Fluid.Examples.Tanks.ThreeTanks",
        2.321564026201538e-3,
        2.3215663733618555e-3,
    ),
    (
        "Mechanics.MultiBody.Examples.Constraints.UniversalConstraint",
        1.041421861564107e-4,
        1.1716710273558721e-4,
    ),
    (
        "Mechanics.MultiBody.Examples.Elementary.PointGravityWithPointMasses",
        6.46903648413382e-6,
        7.87954785673221e-6,
    ),
    (
        "Mechanics.MultiBody.Examples.Loops.Engine1b",
        3.0058255208348116e-5,
        3.005826415360494e-5,
    ),
    (
        "Thermal.FluidHeatFlow.Examples.TwoTanks",
        4.384945880639491e-7,
        4.3849458806403995e-7,
    ),
    (
        "Electrical.PowerConverters.Examples.ACDC.RectifierBridge2mPulse.ThyristorBridge2mPulse_DC_Drive",
        1.0298113400585475e-5,
        1.0535984399436123e-5,
    ),
    (
        "Fluid.Examples.AST_BatchPlant.Test.TwoTanks",
        1.1487707681880914e-1,
        1.1487707721132216e-1,
    ),
    (
        "Fluid.Examples.Tanks.EmptyTanks",
        3.4285372778675794e-3,
        3.428537302451023e-3,
    ),
];

/// A change in the last bit of a model's error is not a rise.
#[test]
fn a_rise_in_the_last_bit_is_not_ranked() {
    assert!(!risen(4.384_945_880_639_491e-7, 4.384_945_880_640_399_5e-7));
    assert!(!risen(
        1.148_770_768_188_091_4e-1,
        1.148_770_770_556_213_6e-1
    ));
}

/// A model that amplifies a last-bit change moves by a fraction of its own
/// error: `AST_BatchPlant.Test.OneTank` by 0.67%.
#[test]
fn a_rise_inside_the_band_is_not_ranked() {
    assert!(!risen(
        1.270_824_158_972_917_6e-2,
        1.279_305_409_064_303_3e-2
    ));
}

/// Under the ranking floor a model is at the reference's own resolution:
/// `PointGravityWithPointMasses` rises 22%, at 7.9e-6, where the OpenModelica
/// reference is itself 9.4e-6 from the tight-tolerance solution.
#[test]
fn a_rise_under_the_ranking_floor_is_not_ranked() {
    assert!(!risen(6.469_036_484_133_82e-6, 7.879_547_856_732_21e-6));
}

/// A rise that leaves the band is still listed, and must be stated.
#[test]
fn a_rise_beyond_the_band_is_ranked() {
    assert!(risen(1.0e-3, 1.5e-3));
    assert!(risen(1.270_824_158_972_917_6e-2, 1.4e-2));
    // From under the floor to above it, and beyond the band.
    assert!(risen(6.0e-6, 2.0e-4));
}

/// Of the recorded rises, only `UniversalConstraint`'s is ranked: it is plus
/// and minus pi on a branch cut, which the angle comparison removes at its
/// source, not the band.
#[test]
fn of_the_recorded_rises_only_the_branch_cut_is_ranked() {
    let ranked = RECORDED_RISES
        .iter()
        .filter(|(_, before, after)| risen(*before, *after))
        .map(|(model, _, _)| *model)
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(
        ranked.into_iter().collect::<Vec<_>>(),
        ["Mechanics.MultiBody.Examples.Constraints.UniversalConstraint"]
    );
}
