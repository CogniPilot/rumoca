//! Keep a slow solver responsive without changing its integration step or controller clocks.
const FRAME_SECONDS: f64 = 1.0 / 60.0;
pub(crate) const MAX_INTERVAL: f64 = 1.0;

/// A limit on simulated seconds per host request, learned from completed work.
pub struct StepPacer {
    limit: f64,
}

impl Default for StepPacer {
    fn default() -> Self {
        Self {
            limit: FRAME_SECONDS / 2.0,
        }
    }
}

impl StepPacer {
    pub fn interval(&self, requested: f64) -> f64 {
        requested.clamp(0., self.limit)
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
