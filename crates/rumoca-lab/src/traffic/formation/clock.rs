//! Synchronous formation steps use the same sampled models as the browser workers.
pub use crate::deck::instruments::{
    FleetDeparture::Input as FleetDeparture, FleetDispatch::Input as FleetDispatch,
    FleetNotice::Input as FleetNotice, FleetRate::Input as FleetRate,
    MatchNotice::Input as MatchNotice,
};
use std::time::{Duration, Instant};

evaluator!(fleet_clock);
evaluator!(fleet_deadline);
evaluator!(fleet_component);
evaluator!(fleet_observation);

fn synchronous(rate: f64) -> impl Fn(&str) -> f64 {
    fleet_clock::sample([
        ("reduced", 0.),
        ("remaining", 0.),
        ("rate", rate),
        ("batching", 0.),
    ])
    .expect("positive playback speed")
}

pub fn tick_seconds() -> f64 {
    static STEP: std::sync::LazyLock<f64> =
        std::sync::LazyLock::new(|| synchronous(1.)("stepSize"));
    *STEP
}

pub fn budget(rate: f64) -> Duration {
    Duration::from_secs_f64(synchronous(rate)("budgetMs") / 1000.)
}

/// Called on timeout. Both wall times are local to the current process.
pub fn deadline(previous: Instant, now: Instant, rate: f64) -> Instant {
    // The timeout was armed before the previous deadline, or already late.
    let now = now.max(previous);
    let due = fleet_deadline::sample([
        ("lateMs", (now - previous).as_secs_f64() * 1000.),
        ("periodMs", synchronous(rate)("periodMs")),
        ("rate", rate),
        ("batching", 0.),
    ])
    .expect("finite formation deadline");
    let offset = due("delayMs") / 1000.;
    let delta = Duration::from_secs_f64(offset.abs());
    if offset < 0. {
        now.checked_sub(delta).unwrap_or(now)
    } else {
        now + delta
    }
}

pub fn damage(health: u8) -> f64 {
    fleet_component::sample([("health", f64::from(health))]).expect("component integrity")("damage")
}

pub struct Observation {
    pub heading: f64,
    pub pitch: f64,
    pub crashed: bool,
    pub terrain_alert: bool,
    pub on_runway: bool,
    pub climbed: bool,
    pub low: bool,
}

pub fn observation(
    heading: f64,
    pitch: f64,
    height: f64,
    crash: f64,
    terrain: f64,
    pull_up: f64,
) -> Result<Observation, &'static str> {
    let field = fleet_observation::sample([
        ("hudHeading", heading),
        ("hudPitch", pitch),
        ("height", height),
        ("crashTime", crash),
        ("terrain", terrain),
        ("pullUp", pull_up),
    ])?;
    Ok(Observation {
        heading: field("heading"),
        pitch: field("pitch"),
        crashed: field("crashed") > 0.,
        terrain_alert: field("terrainAlert") > 0.,
        on_runway: field("onRunway") > 0.,
        climbed: field("climbed") > 0.,
        low: field("low") > 0.,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn synchronous_steps_keep_one_tick_and_one_period_of_catch_up() {
        let start = Instant::now();
        for rate in [0.25, 1., 3., 4., 10., 20.] {
            let period = Duration::from_secs_f64(0.04 / rate);
            assert_eq!(tick_seconds(), 0.04);
            assert_eq!(synchronous(rate)("count"), 1.);
            assert_eq!(synchronous(rate)("sampleInputs"), 1.);
            assert_eq!(budget(rate), period);
            assert_eq!(
                deadline(start + period, start, rate),
                start + period + period
            );
            for lag in [0, 1, 37, 101, 2000] {
                let now = start + Duration::from_millis(lag);
                assert_eq!(
                    deadline(start, now, rate),
                    (start + period).max(now - period)
                );
            }
        }
    }

    #[test]
    fn observed_attitude_and_seat_signals_follow_the_shared_panel() {
        let ground = observation(180., 45., 7., -1., 0., 0.).unwrap();
        assert!(ground.on_runway && !ground.climbed && !ground.crashed && !ground.terrain_alert);
        assert_eq!(ground.heading, std::f64::consts::PI);
        assert_eq!(ground.pitch, std::f64::consts::FRAC_PI_4);
        let edge = observation(0., 0., 110., 0., 0., 1.).unwrap();
        assert!(!edge.on_runway && !edge.climbed && edge.crashed && edge.terrain_alert);
        assert!(observation(0., 0., 111., -1., 0., 0.).unwrap().climbed);
        assert_eq!(damage(73), 0.27);
        assert_eq!(damage(0), 1.);
    }
}
