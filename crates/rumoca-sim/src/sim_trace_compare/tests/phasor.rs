//! The phasor comparison rule: angles compare on the circle, and a sample is
//! dropped only where the phasor is zero in both traces and its components
//! are compared and high.

use super::*;
use rumoca_ir_solve::{SolvePhasor, SolvePhasorComponents, SolvePhasorFunction};
use std::f64::consts::PI;

const SAMPLES: usize = 101;

fn times() -> Vec<f64> {
    (0..SAMPLES)
        .map(|i| i as f64 / (SAMPLES - 1) as f64)
        .collect()
}

fn column(f: impl Fn(f64) -> f64) -> Vec<f64> {
    times().into_iter().map(f).collect()
}

/// A trace of the channels `y`, `y.re`, and `y.im`, carrying the phasor
/// record of `y` when `function` is given.
fn phasor_trace(
    model: &str,
    channels: [Vec<f64>; 3],
    function: Option<SolvePhasorFunction>,
) -> SimTrace {
    let mut trace = trace(
        model,
        times(),
        vec!["y", "y.re", "y.im"],
        channels.into_iter().collect(),
    );
    trace.variable_meta = function.map(|function| {
        ["y", "y.re", "y.im"]
            .into_iter()
            .map(|name| SimTraceVariableMeta {
                name: name.to_string(),
                role: Some("algebraic".to_string()),
                value_type: Some("Real".to_string()),
                variability: Some("continuous".to_string()),
                time_domain: Some("continuous-time".to_string()),
                state_coordinate: None,
                phasor: (name == "y").then(|| SolvePhasor {
                    function,
                    components: Some(SolvePhasorComponents {
                        re: "y.re".to_string(),
                        im: "y.im".to_string(),
                    }),
                }),
            })
            .collect()
    });
    trace
}

/// `trace` with the phasor of `y` recorded without its components, as for an
/// angle whose `atan2` operands are not both visible scalars.
fn without_components(mut trace: SimTrace) -> SimTrace {
    for meta in trace.variable_meta.iter_mut().flatten() {
        if let Some(phasor) = meta.phasor.as_mut() {
            phasor.components = None;
        }
    }
    trace
}

fn compare(rumoca: &SimTrace, omc: &SimTrace) -> ModelDeviationMetric {
    compare_model_traces("PhasorFixture", rumoca, omc, None).expect("fixture traces compare")
}

fn error_of(metric: &ModelDeviationMetric, name: &str) -> f64 {
    metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == name)
        .unwrap_or_else(|| panic!("fixture must report channel {name}"))
        .bounded_normalized_l1_error
}

fn is_high(error: f64) -> bool {
    error < HIGH_AGREEMENT_CHANNEL_THRESHOLD
}

/// A unit phasor on the negative real axis lies on the `atan2` branch cut:
/// `pi` in one trace and `-pi` in the other are the same angle.
#[test]
fn angles_across_the_branch_cut_agree() {
    let re = column(|_| -1.0);
    let im = column(|_| 0.0);
    let rumoca =
        |function| phasor_trace("rumoca", [column(|_| PI), re.clone(), im.clone()], function);
    let omc = phasor_trace("omc", [column(|_| -PI), re.clone(), im.clone()], None);

    let pointwise = compare(&rumoca(None), &omc);
    assert!(!is_high(error_of(&pointwise, "y")));

    let metric = compare(&rumoca(Some(SolvePhasorFunction::Angle)), &omc);
    assert_eq!(error_of(&metric, "y"), 0.0);
    assert!(metric.undefined_phasor_channels.is_empty());
}

/// An angle resting on the branch cut takes `pi` or `-pi` by the sign of a
/// roundoff-sized operand, sample by sample and differently in each trace
/// (MSL `Frames.axesRotationsAngles`). Recorded without components it still
/// compares on the circle.
#[test]
fn an_angle_without_components_agrees_across_the_branch_cut() {
    let flipping = |period: usize| {
        times()
            .iter()
            .enumerate()
            .map(|(k, _)| {
                if (k / period).is_multiple_of(2) {
                    PI
                } else {
                    -PI
                }
            })
            .collect::<Vec<_>>()
    };
    let other = column(|t| t);
    let rumoca = |function| {
        without_components(phasor_trace(
            "rumoca",
            [flipping(2), other.clone(), other.clone()],
            function,
        ))
    };
    let omc = phasor_trace("omc", [flipping(3), other.clone(), other.clone()], None);

    assert!(!is_high(error_of(&compare(&rumoca(None), &omc), "y")));

    let metric = compare(&rumoca(Some(SolvePhasorFunction::Angle)), &omc);
    assert_eq!(error_of(&metric, "y"), 0.0);
    assert!(metric.undefined_phasor_channels.is_empty());
}

/// The zero test reads the component channels. Without them no sample is
/// dropped, so a disagreement while some phasor is zero stays an error.
#[test]
fn an_angle_without_components_never_drops_a_sample() {
    let on = |t: f64| if t < 0.5 { 0.0 } else { 1.0 };
    let re = column(on);
    let im = column(|t| 0.5 * on(t));
    let angle =
        |zero_angle: f64| column(move |t| if t < 0.5 { zero_angle } else { 0.5_f64.atan() });
    let omc = phasor_trace("omc", [angle(0.0), re.clone(), im.clone()], None);
    let rumoca = without_components(phasor_trace(
        "rumoca",
        [angle(-PI), re, im],
        Some(SolvePhasorFunction::Angle),
    ));

    let metric = compare(&rumoca, &omc);
    let channel = metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == "y")
        .expect("angle channel is compared");
    assert!(!is_high(channel.bounded_normalized_l1_error));
    let evidence = channel.phasor.as_ref().expect("the angle rule applied");
    assert_eq!(evidence.undefined_samples, 0);
    assert_eq!(evidence.components, None);
}

/// A real phase error at a nonzero magnitude keeps its full arc, also when it
/// straddles the branch cut, where the shortest arc is not the raw difference.
#[test]
fn a_phase_error_at_nonzero_magnitude_is_flagged() {
    let omc_angle = |t: f64| 2.6 + 0.5 * t;
    let omc = phasor_trace(
        "omc",
        [
            column(omc_angle),
            column(|t| omc_angle(t).cos()),
            column(|t| omc_angle(t).sin()),
        ],
        None,
    );
    let rumoca_angle = |t: f64| omc_angle(t) + 0.4;
    let wrapped = |t: f64| {
        let angle = rumoca_angle(t);
        if angle > PI { angle - 2.0 * PI } else { angle }
    };
    let rumoca = phasor_trace(
        "rumoca",
        [
            column(wrapped),
            column(|t| rumoca_angle(t).cos()),
            column(|t| rumoca_angle(t).sin()),
        ],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    let channel = metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == "y")
        .expect("angle channel is compared");
    assert!(!is_high(channel.bounded_normalized_l1_error));
    assert!(
        (channel.mean_abs_error - 0.4).abs() < 1e-9,
        "the error is the 0.4 rad arc, not the raw difference across the cut: {}",
        channel.mean_abs_error
    );
    assert_eq!(
        channel.phasor.as_ref().map(|p| p.undefined_samples),
        Some(0)
    );
}

/// While the phasor is exactly zero `atan2` returns whatever its signed zeros
/// select; those samples are dropped when the components agree.
#[test]
fn a_zero_phasor_with_agreeing_components_is_dropped() {
    let on = |t: f64| if t < 0.5 { 0.0 } else { 1.0 };
    let re = column(on);
    let im = column(|t| 0.5 * on(t));
    let angle =
        |zero_angle: f64| column(move |t| if t < 0.5 { zero_angle } else { 0.5_f64.atan() });
    let omc = phasor_trace("omc", [angle(0.0), re.clone(), im.clone()], None);
    let rumoca = |function| phasor_trace("rumoca", [angle(-PI), re.clone(), im.clone()], function);

    assert!(!is_high(error_of(&compare(&rumoca(None), &omc), "y")));

    let metric = compare(&rumoca(Some(SolvePhasorFunction::Angle)), &omc);
    assert_eq!(error_of(&metric, "y"), 0.0);
    let channel = metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == "y")
        .unwrap();
    assert_eq!(
        channel.phasor.as_ref().map(|p| p.undefined_samples),
        Some(SAMPLES / 2)
    );
    assert_eq!(channel.initial_abs_error, None);
}

/// A phasor zero in both traces throughout leaves its angle without a sample:
/// the channel is reported as undefined, not compared.
#[test]
fn an_angle_of_a_phasor_zero_throughout_is_undefined() {
    let residue = |scale: f64| column(move |_| 4.0e-15 * scale);
    let omc = phasor_trace(
        "omc",
        [column(|_| -2.761), residue(1.0), residue(-1.0)],
        None,
    );
    let rumoca = phasor_trace(
        "rumoca",
        [column(|_| -2.678), residue(0.8), residue(-0.9)],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    assert_eq!(metric.undefined_phasor_channels, ["y"]);
    assert_eq!(metric.compared_variables, 2);
    assert!(
        metric
            .worst_variables
            .iter()
            .all(|channel| channel.name != "y")
    );
}

/// The zero test never decides on the angle alone: when a component channel
/// disagrees, a zero-phasor sample keeps its angle evidence.
#[test]
fn a_zero_phasor_with_disagreeing_components_is_flagged() {
    let on = |t: f64| if t < 0.5 { 0.0 } else { t - 0.5 };
    let omc = phasor_trace("omc", [column(|_| 0.0), column(on), column(|_| 0.0)], None);
    let rumoca = phasor_trace(
        "rumoca",
        [
            column(|t| if t < 0.5 { -PI } else { 0.0 }),
            column(|t| 3.0 * on(t)),
            column(|_| 0.0),
        ],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    assert!(!is_high(error_of(&metric, "y.re")));
    assert!(!is_high(error_of(&metric, "y")));
    let channel = metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == "y")
        .unwrap();
    assert_eq!(
        channel.phasor.as_ref().map(|p| p.undefined_samples),
        Some(0)
    );
}

/// A power factor `cos(arg(Complex(P, Q)))` is undefined at zero power but
/// is not an angle: it takes the drop rule only, never a wrap.
#[test]
fn a_power_factor_takes_only_the_zero_rule() {
    let on = |t: f64| if t < 0.5 { 0.0 } else { t - 0.5 };
    let p = column(on);
    let q = column(|_| 0.0);
    let omc = phasor_trace("omc", [column(|_| 1.0), p.clone(), q.clone()], None);
    let rumoca = phasor_trace(
        "rumoca",
        [
            column(|t| if t < 0.5 { -1.0 } else { 1.0 }),
            p.clone(),
            q.clone(),
        ],
        Some(SolvePhasorFunction::CosineOfAngle),
    );
    assert_eq!(error_of(&compare(&rumoca, &omc), "y"), 0.0);

    let shifted = phasor_trace(
        "rumoca",
        [
            column(|t| if t < 0.5 { -1.0 } else { 1.0 - 2.0 * PI }),
            p,
            q,
        ],
        Some(SolvePhasorFunction::CosineOfAngle),
    );
    assert!(!is_high(error_of(&compare(&shifted, &omc), "y")));
}

/// A real phasor `V_m = 90 cos(2 pi t)` on both axes of the branch cut, as
/// MSL SMPM_CurrentSource's single-phase converter records it.
fn real_phasor() -> [Vec<f64>; 2] {
    [column(|t| 90.0 * (2.0 * PI * t).cos()), column(|_| 0.0)]
}

fn defects_of(metric: &ModelDeviationMetric) -> Vec<&ReferenceDefect> {
    metric.reference_defects.iter().collect()
}

/// OMC records `arg(V_m) = 0` throughout, also where `V_m` is negative and
/// its `atan2` angle is `pi`: no choice of signs makes that the angle of its
/// own components. The channel is a reference defect, not Rumoca error, and
/// its agreeing components carry the verdict.
#[test]
fn a_reference_angle_that_contradicts_its_own_components_is_a_reference_defect() {
    let [re, im] = real_phasor();
    let ours = re.iter().map(|&re| 0.0_f64.atan2(re)).collect::<Vec<_>>();
    let omc = phasor_trace("omc", [column(|_| 0.0), re.clone(), im.clone()], None);
    let rumoca =
        |function| phasor_trace("rumoca", [ours.clone(), re.clone(), im.clone()], function);

    let pointwise = compare(&rumoca(None), &omc);
    assert!(!is_high(error_of(&pointwise, "y")));
    assert!(pointwise.reference_defects.is_empty());

    let metric = compare(&rumoca(Some(SolvePhasorFunction::Angle)), &omc);
    assert_eq!(
        defects_of(&metric),
        [&ReferenceDefect::PhasorAngle {
            channel: "y".to_string()
        }]
    );
    assert_eq!(metric.compared_variables, 2);
    assert!(
        metric
            .worst_variables
            .iter()
            .all(|channel| channel.name != "y")
    );
    assert!(metric.undefined_phasor_channels.is_empty());
}

/// The signs are the model's: a Rumoca angle `atan2(-im, re)` of its
/// components, against a reference that is no `atan2` of its own under any
/// signs, is the same verdict.
#[test]
fn a_contradicted_reference_is_judged_under_rumocas_signs() {
    let theta = |t: f64| 3.0 * t - 1.5;
    let re = column(|t| theta(t).cos());
    let im = column(|t| theta(t).sin());
    let omc = phasor_trace("omc", [column(|_| 0.0), re.clone(), im.clone()], None);
    let rumoca = phasor_trace(
        "rumoca",
        [column(|t| -theta(t)), re, im],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    assert_eq!(
        defects_of(&metric),
        [&ReferenceDefect::PhasorAngle {
            channel: "y".to_string()
        }]
    );
}

/// A Rumoca angle of the wrong signs, `atan2(-im, re)` against a reference
/// `atan2(im, re)`, is the angle of its own components too; the reference
/// fits its signs, so it is no defect and the error stands.
#[test]
fn a_rumoca_angle_of_the_wrong_signs_keeps_its_error() {
    let theta = |t: f64| 3.0 * t - 1.5;
    let re = column(|t| theta(t).cos());
    let im = column(|t| theta(t).sin());
    let omc = phasor_trace("omc", [column(theta), re.clone(), im.clone()], None);
    let rumoca = phasor_trace(
        "rumoca",
        [column(|t| -theta(t)), re, im],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    assert!(!is_high(error_of(&metric, "y")));
    assert!(metric.reference_defects.is_empty());
}

/// A Rumoca angle that is no `atan2` of Rumoca's own components is never
/// excused, also when the reference contradicts its own components too.
#[test]
fn a_rumoca_angle_that_contradicts_its_own_components_keeps_its_error() {
    let [re, im] = real_phasor();
    let theirs = re.iter().map(|&re| 0.0_f64.atan2(re)).collect::<Vec<_>>();
    for reference in [theirs, column(|_| 0.0)] {
        let omc = phasor_trace("omc", [reference, re.clone(), im.clone()], None);
        let rumoca = phasor_trace(
            "rumoca",
            [column(|_| 1.0), re.clone(), im.clone()],
            Some(SolvePhasorFunction::Angle),
        );

        let metric = compare(&rumoca, &omc);
        assert!(!is_high(error_of(&metric, "y")));
        assert!(metric.reference_defects.is_empty());
    }
}

/// A reference angle off its components' `atan2` by less than the
/// component comparison resolves (here 0.01 rad, as a reference written at
/// low precision) fits them: it is compared, not reported.
#[test]
fn a_reference_angle_within_the_component_resolution_is_compared() {
    let theta = |t: f64| 3.0 * t - 1.5;
    let re = column(|t| theta(t).cos());
    let im = column(|t| theta(t).sin());
    let omc = phasor_trace(
        "omc",
        [
            column(|t| theta(t) + 0.01 * (40.0 * t).sin()),
            re.clone(),
            im.clone(),
        ],
        None,
    );
    let rumoca = phasor_trace(
        "rumoca",
        [column(theta), re, im],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    assert!(is_high(error_of(&metric, "y")));
    assert!(metric.reference_defects.is_empty());
}

/// The reference is judged only against components that agree: when a
/// component disagrees, the angle keeps its error.
#[test]
fn a_contradicted_reference_needs_agreeing_components() {
    let [re, im] = real_phasor();
    let ours = re.iter().map(|&re| 0.0_f64.atan2(re)).collect::<Vec<_>>();
    let omc = phasor_trace("omc", [column(|_| 0.0), re.clone(), im.clone()], None);
    let rumoca = phasor_trace(
        "rumoca",
        [ours, re.iter().map(|re| 3.0 * re).collect(), im],
        Some(SolvePhasorFunction::Angle),
    );

    let metric = compare(&rumoca, &omc);
    assert!(!is_high(error_of(&metric, "y.re")));
    assert!(!is_high(error_of(&metric, "y")));
    assert!(metric.reference_defects.is_empty());
}

/// A reference that is the `atan2` of its own components apart from one
/// sample (here off by 0.5 rad, or reading 5000, which is an isolated spike)
/// still fits its signs, so it does not excuse a Rumoca angle of the wrong
/// signs: the error stands.
#[test]
fn one_bad_reference_sample_does_not_excuse_the_wrong_signs() {
    let theta = |t: f64| 3.0 * t - 1.5;
    let re = column(|t| theta(t).cos());
    let im = column(|t| theta(t).sin());
    for bad in [theta(0.3) + 0.5, 5e3] {
        let mut reference = column(theta);
        reference[30] = bad;
        let omc = phasor_trace("omc", [reference, re.clone(), im.clone()], None);
        let rumoca = phasor_trace(
            "rumoca",
            [column(|t| -theta(t)), re.clone(), im.clone()],
            Some(SolvePhasorFunction::Angle),
        );

        let metric = compare(&rumoca, &omc);
        assert!(
            !metric
                .reference_defects
                .iter()
                .any(|defect| matches!(defect, ReferenceDefect::PhasorAngle { .. })),
            "bad sample {bad}: {:?}",
            metric.reference_defects
        );
        assert!(!is_high(error_of(&metric, "y")), "bad sample {bad}");
    }
}
