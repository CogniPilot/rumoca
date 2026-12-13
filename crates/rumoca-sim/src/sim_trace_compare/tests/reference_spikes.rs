//! A whole-model comparison against a reference with an isolated spike (#996).

use super::*;

/// The shape of #996: Rumoca and the reference agree on a 100 Hz loss wave,
/// but one reference sample reads 2.5e14 instead of a few hundred watts.
fn loss_wave(spike: Option<(usize, f64)>) -> (Vec<f64>, Vec<f64>) {
    let times = (0..2001).map(|k| k as f64 * 1e-3).collect::<Vec<_>>();
    let mut values = times
        .iter()
        .map(|t| 1203.0 * (2.0 * std::f64::consts::PI * 100.0 * t).sin().powi(2))
        .collect::<Vec<_>>();
    if let Some((k, value)) = spike {
        values[k] = value;
    }
    (times, values)
}

#[test]
fn an_isolated_reference_spike_is_a_named_reference_defect_not_rumoca_error() {
    let (times, rumoca_loss) = loss_wave(None);
    let (_, omc_loss) = loss_wave(Some((1500, 2.5146e14)));
    let rumoca = trace("M", times.clone(), vec!["loss"], vec![rumoca_loss]);
    let omc = trace("M", times.clone(), vec!["loss"], vec![omc_loss]);
    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("compare");
    let loss = channel_metric(&metric, "loss");
    assert_eq!(loss.reference_spike_times, vec![times[1500]]);
    assert!(
        loss.bounded_normalized_l1_error < 1e-9,
        "the spike is not scored: {}",
        loss.bounded_normalized_l1_error
    );
    assert_eq!(
        metric.reference_defects,
        vec![ReferenceDefect::IsolatedSpike {
            channel: "loss".to_string(),
            time: times[1500],
        }]
    );
}

#[test]
fn rumoca_error_next_to_a_reference_spike_is_still_scored() {
    // The same spike, but Rumoca is wrong everywhere else (a 2x scale error):
    // only the spike's own neighbourhood leaves the score.
    let (times, rumoca_loss) = loss_wave(None);
    let rumoca_loss = rumoca_loss.into_iter().map(|v| 2.0 * v).collect();
    let (_, omc_loss) = loss_wave(Some((1500, 2.5146e14)));
    let rumoca = trace("M", times.clone(), vec!["loss"], vec![rumoca_loss]);
    let omc = trace("M", times, vec!["loss"], vec![omc_loss]);
    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("compare");
    let loss = channel_metric(&metric, "loss");
    assert!(
        loss.bounded_normalized_l1_error > 0.3,
        "a real scale error still deviates: {}",
        loss.bounded_normalized_l1_error
    );
    assert_eq!(metric.reference_defects.len(), 1);
}
