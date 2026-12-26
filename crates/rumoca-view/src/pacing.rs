//! Keep a slow solver responsive without changing its integration step or controller clocks.
use std::time::Duration;

const PERIOD: Duration = Duration::from_nanos(16_666_667);
const FRAME_SECONDS: f64 = 1.0 / 60.0;
pub(crate) const MAX_INTERVAL: f64 = 1.0;

/// A limit on simulated seconds per host request, learned from completed work.
pub struct StepPacer {
    limit: f64,
    last: Option<Duration>,
    due: f64,
    speed: f64,
}

impl Default for StepPacer {
    fn default() -> Self {
        Self {
            limit: FRAME_SECONDS / 2.0,
            last: None,
            due: 0.,
            speed: 0.,
        }
    }
}

impl StepPacer {
    pub fn interval(&self, requested: f64) -> f64 {
        requested.clamp(0., self.limit)
    }

    /// Pick the next solver interval at a monotonic host time. Only completed
    /// jobs consume the clock. A brief overrun can be caught up on the next job.
    pub fn tick(&mut self, now: Duration, speed: f64) -> f64 {
        if speed != self.speed || !(speed.is_finite() && speed > 0.) {
            self.speed = speed;
            self.last = (speed > 0.).then_some(now);
            self.due = 0.;
            return 0.;
        }
        if !self.wait(now).is_zero() {
            return 0.;
        }
        let elapsed = self
            .last
            .replace(now)
            .map_or(0., |last| now.saturating_sub(last).as_secs_f64());
        let requested = (self.due + elapsed * speed).min(0.1 * speed);
        let dt = self.interval(requested);
        self.due = requested - dt;
        dt
    }

    /// Keep one job per frame at steady state and allow back-to-back
    /// jobs when a limited step left an interval waiting to be solved.
    pub fn wait(&self, now: Duration) -> Duration {
        match self.last {
            None => Duration::MAX,
            Some(_) if self.due >= self.limit.min(self.speed * FRAME_SECONDS) => Duration::ZERO,
            Some(last) => PERIOD.saturating_sub(now.saturating_sub(last)),
        }
    }

    pub fn observe(&mut self, advanced: f64, wall: f64) {
        if !advanced.is_finite() || !wall.is_finite() || advanced <= 0. || wall <= 0. {
            return;
        }
        // Back off quickly after an overrun. Grow gradually when the worker has spare time.
        let estimate = advanced * FRAME_SECONDS / wall;
        let next = if estimate < self.limit {
            estimate
        } else {
            self.limit + 0.25 * (estimate.min(5.0 * self.limit) - self.limit)
        };
        self.limit = next.clamp(0.0005, MAX_INTERVAL);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn delayed_jobs_do_not_lose_elapsed_time() {
        let mut pacer = StepPacer::default();
        let now = Duration::from_secs(1);
        let speed = 20.;
        assert_eq!(pacer.tick(now, speed), 0.);
        assert_eq!(pacer.wait(now), PERIOD);
        let late = now + Duration::from_millis(46);
        let mut elapsed = pacer.tick(late, speed);
        assert_eq!(pacer.wait(late), Duration::ZERO);
        for _ in 0..12 {
            let dt = pacer.tick(late, speed);
            pacer.observe(dt, dt / 50.);
            elapsed += dt;
        }
        let end = late + PERIOD;
        elapsed += pacer.tick(end, speed);
        assert!((elapsed - (end - now).as_secs_f64() * speed).abs() < 1e-12);
    }

    #[test]
    fn speed_changes_pause_and_suspend_cannot_replay_backlog() {
        let mut pacer = StepPacer::default();
        let now = Duration::from_secs(1);
        pacer.tick(now, 20.);
        pacer.tick(now + PERIOD, 20.);
        assert_eq!(pacer.tick(now + PERIOD, 0.), 0.);
        assert_eq!(pacer.wait(now + PERIOD), Duration::MAX);
        let resume = now + Duration::from_secs(300);
        assert_eq!(pacer.tick(resume, 0.01), 0.);
        assert_eq!(
            pacer.tick(resume + PERIOD, 0.01),
            PERIOD.as_secs_f64() * 0.01
        );
        assert_eq!(pacer.tick(resume + PERIOD, 20.), 0.);
        assert_eq!(pacer.wait(resume + PERIOD), PERIOD);
    }

    #[test]
    fn adapts_to_solver_work_without_speeding_up_slow_motion() {
        let mut pacer = StepPacer::default();
        pacer.observe(0.1, 0.5);
        assert!((pacer.interval(0.4) - FRAME_SECONDS * 0.2).abs() < 1e-12);
        assert_eq!(pacer.interval(0.0001), 0.0001);
        assert_eq!(pacer.interval(0.), 0.);
        for _ in 0..30 {
            let dt = pacer.interval(20. * FRAME_SECONDS);
            pacer.observe(dt, dt / 30.);
        }
        assert_eq!(pacer.interval(1. / 3.), 1. / 3.);
        assert!(pacer.interval(100.) <= MAX_INTERVAL);
    }

    #[test]
    fn startup_and_invalid_samples_cannot_stall_the_clock() {
        let mut pacer = StepPacer::default();
        let step = pacer.interval(1.);
        for (dt, wall) in [(0., 5.), (1., 0.), (f64::NAN, 1.), (1., f64::INFINITY)] {
            pacer.observe(dt, wall);
            assert_eq!(pacer.interval(1.), step);
        }
        pacer.observe(0.0001, 90.);
        assert!(pacer.interval(1.) > 0.);
    }
}
