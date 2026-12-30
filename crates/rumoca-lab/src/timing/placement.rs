//! Measure scene pacing separately from the model used to price Solve operations.
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::*;

/// Wall-clock pacing and real-time simulation must both sustain the preset.
/// Permit half a millisecond of display clock jitter at a vsync boundary.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(js_name = meetsTarget))]
pub fn meets_target(p95_ms: f64, realtime: f64, target_hz: u32) -> bool {
    target_hz > 0
        && p95_ms > 0.
        && p95_ms <= 1000. / f64::from(target_hz) + 0.5
        && realtime.is_finite()
        && realtime >= 0.98
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn timing_and_physics_both_constrain_throughput() {
        assert!(meets_target(16.8, 1., 60));
        assert!(!meets_target(16.8, 1., 120));
        assert!(!meets_target(16.8, 0.76, 30));
        assert!(!meets_target(f64::NAN, 1., 60));
    }
}

/// Timing for one live scene after shader compilation and warmup. Both
/// launchers submit one interval per presented frame, in milliseconds.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
#[derive(Clone, Copy, Debug)]
pub struct Cadence {
    pub frames: usize,
    pub fps: f64,
    pub realtime: f64,
    pub p95_ms: f64,
}

#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
impl Cadence {
    pub fn measure(intervals: &mut [f64], simulated_seconds: f64) -> Self {
        let wall = intervals.iter().sum::<f64>() * 0.001;
        let frames = intervals.len();
        if frames == 0 || !wall.is_finite() || intervals.iter().any(|&x| x <= 0.) {
            return Self {
                frames: 0,
                fps: 0.,
                realtime: 0.,
                p95_ms: 0.,
            };
        }
        let index = (frames * 95).div_ceil(100) - 1;
        let (_, p95, _) = intervals.select_nth_unstable_by(index, f64::total_cmp);
        Self {
            frames,
            fps: frames as f64 / wall,
            realtime: simulated_seconds / wall,
            p95_ms: *p95,
        }
    }
}

#[test]
fn slow_presentations_and_paused_simulations_affect_recommendations() {
    let mut gaps = [8.; 100];
    gaps[..6].fill(20.);
    let row = Cadence::measure(&mut gaps, 0.872);
    assert_eq!(row.frames, 100);
    assert_eq!(row.p95_ms, 20.);
    assert!(!meets_target(row.p95_ms, row.realtime, 60));
    assert!(meets_target(row.p95_ms, row.realtime, 30));
    let paused = Cadence::measure(&mut gaps, 0.);
    assert!(!meets_target(paused.p95_ms, paused.realtime, 30));
    assert_eq!(Cadence::measure(&mut [], 0.).frames, 0);
}

/// Collect one preset after warmup. A reset of the Modelica clock, a pause
/// or a hidden tab must never be scored as a run at the target rate.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
pub struct SceneTrial {
    warmup_ms: f64,
    duration_ms: f64,
    first: Option<f64>,
    last: Option<(f64, f64)>,
    baseline: Option<(f64, f64)>,
    intervals: Vec<f64>,
}

#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
impl SceneTrial {
    #[cfg_attr(
        all(target_arch = "wasm32", feature = "scene"),
        wasm_bindgen(constructor)
    )]
    pub fn new(warmup: f64, duration: f64) -> Self {
        Self {
            warmup_ms: warmup * 1000.,
            duration_ms: duration * 1000.,
            first: None,
            last: None,
            baseline: None,
            intervals: Vec::new(),
        }
    }

    pub fn restart(&mut self) {
        self.first = None;
        self.last = None;
        self.baseline = None;
        self.intervals.clear();
    }

    pub fn warming(&self) -> bool {
        self.baseline.is_none()
    }

    pub fn progress(&self) -> f64 {
        match (self.first, self.last) {
            (Some(start), Some((end, _))) => {
                ((end - start) / (self.warmup_ms + self.duration_ms)).clamp(0., 1.)
            }
            _ => 0.,
        }
    }

    pub fn sample(&mut self, now_ms: f64, time: f64) -> Option<Cadence> {
        if !time.is_finite() || !now_ms.is_finite() || time <= 0. {
            self.restart();
            return None;
        }
        if let Some((last, previous)) = self.last {
            if previous > time || last > now_ms {
                self.restart();
            } else if last == now_ms {
                return None;
            }
        }
        let previous = self.last.replace((now_ms, time));
        let start = self.first.get_or_insert(now_ms);
        if now_ms - *start < self.warmup_ms {
            return None;
        }
        let Some((wall, simulation)) = self.baseline else {
            self.baseline = self.last;
            return None;
        };
        self.intervals.push(now_ms - previous?.0);
        if now_ms - wall < self.duration_ms {
            return None;
        }
        let result = Cadence::measure(&mut self.intervals, time - simulation);
        self.restart();
        Some(result)
    }
}

#[test]
fn warmup_hidden_time_and_rewinds_are_excluded_from_trials() {
    let mut trial = SceneTrial::new(0.1, 0.05);
    assert!(trial.sample(10., 0.).is_none());
    assert!(trial.sample(20., 1.).is_none());
    assert!(trial.sample(120., 1.1).is_none());
    assert!(!trial.warming());
    trial.restart();
    assert!(trial.sample(5000., 2.).is_none());
    assert!(trial.sample(5100., 2.1).is_none());
    assert!(trial.sample(5120., 0.1).is_none());
    assert!(trial.warming());
    assert!(trial.sample(5220., 0.2).is_none());
    assert!(trial.sample(5245., 0.225).is_none());
    let result = trial.sample(5270., 0.25).unwrap();
    assert_eq!(result.frames, 2);
    assert_eq!(result.fps, 40.);
    assert!(meets_target(result.p95_ms, result.realtime, 30));
}
