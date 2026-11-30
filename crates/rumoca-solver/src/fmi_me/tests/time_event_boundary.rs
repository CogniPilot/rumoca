//! One judging point for event indicators at a scheduled time event: the
//! retained left value and the root scan read the same side of the boundary,
//! before Event Mode and after it.

use super::*;

/// A harmonic oscillator whose one event indicator reads `time` and crosses
/// zero exactly at its scheduled time event, so the indicator's value at the
/// boundary differs between the boundary's left limit and the instant itself.
fn time_indicator_at_a_time_event() -> solve::SolveModel {
    use solve::LinearOp::{Binary, Const, LoadTime, StoreOutput};
    let mut model = harmonic_oscillator();
    model.problem.events.root_conditions = block(
        vec![vec![
            LoadTime { dst: 0 },
            Const { dst: 1, value: 0.5 },
            Binary {
                dst: 2,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 1,
            },
            StoreOutput { src: 2 },
        ]],
        "fmi_me_time_indicator.mo",
    );
    model.problem.events.scheduled_time_events = vec![0.5];
    refresh_owned(model)
}

/// Run `check` on a live session over [`time_indicator_at_a_time_event`],
/// integrated by the Hermite conformance plugin.
fn with_time_indicator_session(
    check: impl FnOnce(&mut crate::fmi_me::session::MeSimulationSession<'_, '_>),
) {
    use crate::fmi_me::integrator::conformance::{HermiteStepIntegrator, SamplerQuality};
    use crate::fmi_me::session::{MeRetainedComponent, MeSessionOptions, MeSessionOptionsInput};

    let model = time_indicator_at_a_time_event();
    let config = MeInstanceConfig::new("fmi-me-session", 1.0e-6, 0.0, 1.0)
        .expect("fixture instance configuration constructs");
    let mut retained =
        MeRetainedComponent::instantiate(MeModelSource::fixture(&model), &config, None)
            .expect("the time-indicator fixture instantiates");
    let options = MeSessionOptions::new(MeSessionOptionsInput {
        start_time: 0.0,
        stop_time: Some(1.0),
        relative_tolerance: 1.0e-8,
        absolute_tolerance: 1.0e-8,
        output_interval: 0.1,
        root_scan_resolution: 0.05,
        root_location_tolerance: 1.0e-10,
        max_wall_seconds: None,
        records_trace: false,
    })
    .expect("the fixture options are admissible");
    let host = retained.lease(options).expect("the sole lease is granted");
    let state_count = host.state_count();
    let mut session = host
        .into_session(Some(Box::new(HermiteStepIntegrator::new(
            state_count,
            SamplerQuality::Native,
        ))))
        .expect("a state-carrying plugin is admitted");
    check(&mut session);
}

/// The retained left value and the root scan judge an indicator at one point,
/// including the side of a time event: on the boundary instant both read its
/// left limit. Before this was one parameter of the shared helper, the retained
/// read set no boundary and read the instant itself (latent: event processing
/// replaced that value before any scan paired it).
#[test]
fn retained_indicators_take_the_scan_event_boundary() {
    with_time_indicator_session(|session| {
        let (retained_values, scan_values) =
            session.verification_retained_and_scan_indicators_at(0.5);
        assert_eq!(scan_values.len(), 1);
        assert!(
            scan_values[0] < 0.0,
            "the scan reads the boundary's left limit: {scan_values:?}"
        );
        assert_eq!(
            retained_values
                .iter()
                .map(|v| v.to_bits())
                .collect::<Vec<_>>(),
            scan_values.iter().map(|v| v.to_bits()).collect::<Vec<_>>(),
            "retained {retained_values:?} vs scan {scan_values:?}"
        );
    });
}

/// A time event settles once. After Event Mode at the boundary, the retained
/// indicators are the lower side of the next scan, so they are judged against
/// the next boundary, not the instant just settled. Judged against the settled
/// instant, `time - 0.5` is retained at its left limit (negative) while the
/// next scan reads it at or past 0.5 (not negative): a crossing the time event
/// already handled, found again as a state event.
#[test]
fn a_time_event_settles_once() {
    use crate::runtime::hotpath_stats;

    with_time_indicator_session(|session| {
        let mut cursor = MeOutputCursor::empty();
        hotpath_stats::reset();
        assert!(matches!(
            session.advance_to(0.8, &mut cursor),
            Ok(MeAdvanceOutcome::Yielded)
        ));
        assert_eq!(session.time().to_bits(), 0.8_f64.to_bits());
        assert_eq!(
            hotpath_stats::snapshot().root_hits,
            0,
            "the time event at 0.5 already settled the indicator's crossing"
        );
    });
}
