//! Monotonic wall-clock samples. Presentation intervals, CPU work and solver
//! deadlines are different quantities even when they have the same units.
use crate::actions::{PHASES, Phase, RANGES, TIMELINE};
use std::{collections::VecDeque, time::Duration};

#[derive(Clone, Copy, Debug, Default)]
pub struct Work {
    ms: [f32; PHASES.len()],
}

impl Work {
    pub fn record(&mut self, phase: Phase, elapsed: Duration) {
        self.ms[phase as usize] += elapsed.as_secs_f32() * 1000.;
    }

    pub fn total(&self) -> f32 {
        self.ms.iter().sum()
    }

    pub fn time(&self, phase: Phase) -> f32 {
        self.ms[phase as usize]
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Measurement {
    pub work: Work,
    pub budget_ms: f32,
    pub interval_ms: Option<f32>,
}

impl Measurement {
    pub fn frame(work: Work, interval: Duration) -> Self {
        Self {
            work,
            budget_ms: 1000. / TIMELINE.target_hz as f32,
            interval_ms: Some(interval.as_secs_f32() * 1000.),
        }
    }

    pub fn job(work: Work, deadline: Duration) -> Self {
        Self {
            work,
            budget_ms: deadline.as_secs_f32() * 1000.,
            interval_ms: None,
        }
    }

    pub fn share(&self, phase: Phase) -> f32 {
        let scale = self.budget_ms.max(self.work.total());
        if scale > 0. {
            self.work.time(phase) / scale
        } else {
            0.
        }
    }

    fn ratio(&self) -> f32 {
        if self.budget_ms > 0. {
            self.work.total() / self.budget_ms
        } else {
            0.
        }
    }

    fn severity(&self) -> f32 {
        self.interval_ms.unwrap_or_else(|| self.ratio())
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Summary {
    pub selected: Option<Measurement>,
    pub measured: usize,
    pub missed: usize,
    pub peak_ratio: f32,
}

impl Summary {
    pub fn timing(self) -> String {
        let Some(sample) = self.selected else {
            return TIMELINE.waiting.to_owned();
        };
        let work = sample.work.total();
        let budget = sample.budget_ms;
        let mut label = format!("{work:.1} ms / {budget:.1} ms");
        if let Some(interval) = sample.interval_ms {
            label.push_str(&format!("  |  {interval:.1} ms interval"));
        }
        if work > budget {
            label.push_str(&format!("  |  {:.1} ms over", work - budget));
        }
        label
    }

    pub fn breakdown(self) -> String {
        let Some(sample) = self.selected else {
            return String::new();
        };
        PHASES
            .iter()
            .filter_map(|style| {
                let ms = sample.work.time(style.phase);
                (ms >= 0.05).then(|| format!("{} {ms:.1} ms", style.label))
            })
            .collect::<Vec<_>>()
            .join("   ")
    }

    pub fn late(self) -> bool {
        self.selected.is_some_and(|sample| sample.ratio() > 1.)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Window {
    pub bars_ms: u32,
    pub hold_ms: u32,
}

impl Default for Window {
    fn default() -> Self {
        Self {
            bars_ms: TIMELINE.initial_ms,
            hold_ms: TIMELINE.initial_ms,
        }
    }
}

impl Window {
    pub fn span_ms(self) -> u32 {
        match (self.bars_ms, self.hold_ms) {
            (0, 0) => TIMELINE.initial_ms,
            (0, hold) => hold,
            (bars, _) => bars,
        }
    }

    pub fn next(value: u32) -> u32 {
        let index = RANGES
            .iter()
            .position(|r| r.duration_ms == value)
            .unwrap_or(0);
        RANGES[(index + 1) % RANGES.len()].duration_ms
    }
}

/// One stream of completed jobs, in host time, independent of the render loop.
#[derive(Clone, Default)]
pub struct Lane {
    samples: VecDeque<(Duration, Measurement)>,
}

impl Lane {
    pub fn record(&mut self, now: Duration, sample: Measurement) {
        let keep = RANGES.iter().map(|r| r.duration_ms).max().unwrap_or(0);
        let oldest = now.saturating_sub(Duration::from_millis(keep.into()));
        while self.samples.front().is_some_and(|(at, _)| *at < oldest) {
            self.samples.pop_front();
        }
        self.samples.push_back((now, sample));
    }

    pub fn summary(&self, now: Duration, window: Window) -> Summary {
        let mut summary = Summary::default();
        let span = Duration::from_millis(window.span_ms().into());
        let live = window.bars_ms == 0;
        for &(at, sample) in self.samples.iter().rev() {
            if at > now {
                continue;
            }
            if live && summary.selected.is_none() {
                summary.selected = Some(sample);
            }
            if now - at > span {
                break;
            }
            if !live
                && summary
                    .selected
                    .is_none_or(|old| sample.severity() > old.severity())
            {
                summary.selected = Some(sample);
            }
            if sample.budget_ms <= 0. {
                continue;
            }
            summary.measured += 1;
            summary.missed += usize::from(sample.ratio() > 1.);
            if live && window.hold_ms > 0 {
                summary.peak_ratio = summary.peak_ratio.max(sample.ratio());
            }
        }
        summary
    }
}

#[derive(Clone, Default)]
pub struct History {
    pub frames: Lane,
    pub jobs: Lane,
}

#[derive(Default)]
pub struct Timeline {
    pub history: History,
    frozen: Option<(Duration, History)>,
}

impl Timeline {
    pub fn freeze(&mut self, now: Duration, paused: bool) {
        if !paused {
            self.frozen = None;
        } else if self.frozen.is_none() {
            self.frozen = Some((now, self.history.clone()));
        }
    }

    pub fn summaries(&self, now: Duration, window: Window) -> [Summary; 2] {
        let (at, history) = self
            .frozen
            .as_ref()
            .map_or((now, &self.history), |(t, h)| (*t, h));
        [
            history.frames.summary(at, window),
            history.jobs.summary(at, window),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn ms(time: u64) -> Duration {
        Duration::from_millis(time)
    }
    fn sample(cpu: u64) -> Work {
        let mut work = Work::default();
        work.record(Phase::Solve, ms(cpu));
        work
    }

    #[test]
    fn frames_select_longest_interval_and_keep_cpu_time_separate() {
        let mut lane = Lane::default();
        lane.record(ms(1), Measurement::frame(sample(12), ms(16)));
        lane.record(ms(2), Measurement::frame(sample(4), ms(53)));
        let frame = lane.summary(ms(3), Window::default()).selected.unwrap();
        assert_eq!(frame.interval_ms, Some(53.));
        assert_eq!(frame.work.total(), 4.);
        assert_eq!(frame.share(Phase::Solve), 4. / frame.budget_ms);
        assert!(lane.summary(ms(2100), Window::default()).selected.is_none());
    }

    #[test]
    fn job_deadlines_scale_independently_and_live_holds_the_peak() {
        let mut lane = Lane::default();
        lane.record(ms(1), Measurement::job(sample(18), ms(20)));
        lane.record(ms(2), Measurement::job(sample(9), ms(5)));
        lane.record(ms(3), Measurement::job(sample(4), ms(20)));
        let worst = lane.summary(ms(4), Window::default());
        assert_eq!((worst.measured, worst.missed), (3, 1));
        assert_eq!(worst.selected.unwrap().work.total(), 9.);
        let live = Window {
            bars_ms: 0,
            hold_ms: 2000,
        };
        let current = lane.summary(ms(4), live);
        assert_eq!(current.selected.unwrap().work.total(), 4.);
        assert_eq!(current.peak_ratio, 1.8);
        assert_eq!(lane.summary(ms(2300), live).peak_ratio, 0.);
    }

    #[test]
    fn a_freeze_keeps_all_ranges_even_when_live_samples_expire() {
        let mut panel = Timeline::default();
        panel
            .history
            .jobs
            .record(ms(10), Measurement::job(sample(20), ms(10)));
        panel.freeze(ms(100), true);
        panel
            .history
            .jobs
            .record(ms(20000), Measurement::job(sample(2), ms(10)));
        assert_eq!(panel.summaries(ms(20001), Window::default())[1].missed, 1);
        panel.freeze(ms(20001), false);
        assert_eq!(panel.summaries(ms(20001), Window::default())[1].missed, 0);
        assert_eq!(panel.history.jobs.samples.len(), 1);
    }

    #[test]
    fn the_generated_ranges_and_legend_cover_the_renderer() {
        const { assert!(TIMELINE.target_hz > 0) };
        assert!(RANGES.iter().any(|r| r.duration_ms == TIMELINE.initial_ms));
        assert_eq!(RANGES.iter().filter(|r| r.duration_ms == 0).count(), 1);
        for (i, style) in PHASES.iter().enumerate() {
            assert_eq!(style.phase as usize, i);
            assert!(style.color <= 0xffffff);
            assert!(!style.label.is_empty());
        }
    }
}
