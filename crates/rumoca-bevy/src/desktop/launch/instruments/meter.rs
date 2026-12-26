use super::{Picker, Runtime, Screen};
use bevy::prelude::*;
use rumoca_view::{
    actions::Phase,
    timing::{Measurement, Summary, Timeline, Work},
};
use std::time::Instant;

#[derive(Resource)]
pub struct Meter {
    origin: Instant,
    begin: Instant,
    mark: Instant,
    work: Work,
    recording: bool,
    timeline: Timeline,
    clear: u32,
    frames: u32,
    sample: Instant,
    simulation: f64,
    pub status: String,
    pub pinned: Option<String>,
    pub lanes: [Summary; 2],
    pub redraw: bool,
}

impl Default for Meter {
    fn default() -> Self {
        let now = Instant::now();
        Self {
            origin: now,
            begin: now,
            mark: now,
            work: default(),
            recording: false,
            timeline: default(),
            clear: 0,
            frames: 0,
            sample: now,
            simulation: 0.,
            status: default(),
            pinned: None,
            lanes: default(),
            redraw: true,
        }
    }
}

impl Meter {
    fn mark(&mut self, phase: Phase) {
        if self.recording {
            let now = Instant::now();
            self.work.record(phase, now - self.mark);
            self.mark = now;
        }
    }

    fn cadence(&mut self, now: Instant, time: f64) -> bool {
        self.frames += 1;
        let elapsed = (now - self.sample).as_secs_f64();
        if elapsed < 0.25 {
            return false;
        }
        let fps = f64::from(self.frames) / elapsed;
        let rate = (time - self.simulation).max(0.) / elapsed;
        self.status = format!("{fps:.1} FPS   |   {rate:.2}x real time");
        self.frames = 0;
        self.simulation = time;
        self.sample = now;
        true
    }

    fn measure(&mut self, now: Instant, runtime: &Runtime, state: &Picker) {
        let at = now - self.origin;
        if self.recording {
            self.timeline
                .history
                .frames
                .record(at, Measurement::frame(self.work, now - self.begin));
        }
        if let Some(port) = &runtime.session {
            port.drain_timings(|end, sample| {
                if let Some(stamp) = end.checked_duration_since(self.origin) {
                    self.timeline.history.jobs.record(stamp, sample);
                }
            });
        }
        let paused = state.overlay.freeze;
        if paused {
            self.pinned.get_or_insert_with(|| self.status.clone());
        } else {
            self.pinned = None;
        }
        self.timeline.freeze(at, paused);
        if self.redraw {
            self.lanes = self.timeline.summaries(at, state.overlay.window);
        }
    }
}

// First-to-first captures presentation stalls. Last ends the CPU sample before
// the renderer submits work and the window system waits for the next frame.
pub fn begin(mut meter: ResMut<Meter>, state: Res<Picker>, runtime: Res<Runtime>) {
    if state.screen != Screen::Running {
        if meter.recording || meter.frames > 0 || !meter.status.is_empty() {
            *meter = default();
        }
        return;
    }
    if meter.clear != state.overlay.clear {
        *meter = Meter {
            clear: state.overlay.clear,
            simulation: runtime.time,
            ..default()
        };
    }
    let now = Instant::now();
    meter.redraw = meter.cadence(now, runtime.time)
        || state.is_changed()
        || state.overlay.timeline != meter.recording;
    if state.overlay.timeline {
        meter.measure(now, &runtime, &state);
    } else if meter.recording {
        meter.timeline = default();
        meter.pinned = None;
    }
    meter.recording = state.overlay.timeline;
    meter.begin = now;
    meter.mark = now;
    meter.work = default();
}

pub fn inputs(mut meter: ResMut<Meter>) {
    meter.mark(Phase::Input);
}

pub fn finish(mut meter: ResMut<Meter>) {
    meter.mark(Phase::Graphics);
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;
    #[test]
    fn rate_uses_wall_time_even_during_a_pause() {
        let mut m = Meter::default();
        let start = m.sample;
        for i in 1..=100 {
            m.cadence(start + Duration::from_millis(i * 125), i as f64 * 0.25);
        }
        assert_eq!(m.status, "8.0 FPS   |   2.00x real time");
        m.cadence(start + Duration::from_secs(13), 25.);
        assert_eq!(m.status, "2.0 FPS   |   0.00x real time");
    }
}
