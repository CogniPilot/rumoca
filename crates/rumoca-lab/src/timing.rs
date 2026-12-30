//! Monotonic wall-clock samples. Presentation intervals, CPU work and solver
//! deadlines are different quantities even when they have the same units.
#[cfg(not(target_arch = "wasm32"))]
pub mod host;
pub mod identification;
pub mod placement;
#[cfg(any(not(target_arch = "wasm32"), feature = "scene", feature = "browser"))]
pub mod predictor;
pub mod probes;
#[cfg(any(not(target_arch = "wasm32"), feature = "scene", feature = "browser"))]
pub mod processor;
#[cfg(feature = "solve-graph")]
pub mod solve;
mod workers;
pub use workers::WorkerSchedule;

use crate::actions::{PHASES, Phase, RANGES, TIMELINE};
pub use crate::deck::instruments::{
    TimingAdvance::Input as TimingAdvance, TimingPanel::Input as TimingPanel,
    TimingPeak::Input as TimingPeak, TimingRates::Input as TimingRates,
};
use crate::deck::instruments::{
    TimingChoice, TimingCursor, TimingLedger, TimingSegment, TimingWindow, TimingWork,
};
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
        self.segment(phase).fraction as f32
    }

    /// A phase width in both normalized coordinates and percentage points.
    pub fn segment(&self, phase: Phase) -> TimingSegment::Output {
        TimingSegment::Input {
            elapsedMs: self.work.total().into(),
            budgetMs: self.budget_ms.into(),
            phaseMs: self.work.time(phase).into(),
        }
        .project()
    }

    /// Budget use, saturation and missed deadline are distinct readouts.
    pub fn timing(&self) -> TimingWork::Output {
        // Native session jobs already carry a deadline in host time.
        TimingWork::Input {
            elapsedMs: self.work.total().into(),
            nominalMs: self.budget_ms.into(),
            simulationRate: 1.,
            wallClock: 1.,
        }
        .project()
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Summary {
    pub selected: Option<Measurement>,
    pub measured: usize,
    pub missed: usize,
    pub peak_ratio: f32,
    pub worst_ms_over: f32,
}

impl Summary {
    pub fn timing(self) -> String {
        let Some(sample) = self.selected else {
            return TIMELINE.waiting.to_owned();
        };
        let work = sample.work.total();
        let timing = sample.timing();
        let budget = timing.budgetMs;
        let mut label = format!("{work:.1} ms / {budget:.1} ms");
        if let Some(interval) = sample.interval_ms {
            label.push_str(&format!("  |  {interval:.1} ms {}", TIMELINE.interval));
        }
        if timing.late > 0. {
            label.push_str(&format!("  |  {:.1} ms {}", timing.overMs, TIMELINE.over));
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
        self.selected
            .is_some_and(|sample| sample.timing().late > 0.)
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
    pub fn project(self) -> TimingWindow::Output {
        TimingWindow::Input {
            barsMs: self.bars_ms.into(),
            holdMs: self.hold_ms.into(),
            initialMs: TIMELINE.initial_ms.into(),
        }
        .project()
    }

    pub fn next(value: u32) -> u32 {
        let index = RANGES
            .iter()
            .position(|r| r.duration_ms == value)
            .unwrap_or(0);
        RANGES[crate::actions::next_choice(index, RANGES.len(), 0).unwrap()].duration_ms
    }
}

/// One stream of completed jobs, in host time, independent of the render loop.
#[derive(Clone, Default)]
pub struct Lane {
    samples: VecDeque<(Duration, Measurement)>,
}

impl Lane {
    pub fn record(&mut self, now: Duration, sample: Measurement) {
        let oldest = now.saturating_sub(Duration::from_millis(TIMELINE.retention_ms.into()));
        while self.samples.front().is_some_and(|(at, _)| *at < oldest) {
            self.samples.pop_front();
        }
        self.samples.push_back((now, sample));
    }

    pub fn summary(&self, now: Duration, window: Window) -> Summary {
        let mut summary = Summary::default();
        let range = window.project();
        let mut previous = (-1., -1.);
        for &(at, sample) in self.samples.iter().rev() {
            // Compare relative stamps so a long uptime cannot perturb a window edge.
            let origin = now.min(at);
            let end_ms = (at - origin).as_secs_f64() * 1000.;
            let cursor = TimingCursor::Input {
                nowMs: (now - origin).as_secs_f64() * 1000.,
                startMs: end_ms,
                endMs: end_ms,
                spanMs: range.spanMs,
                live: range.live,
            }
            .project();
            if cursor.complete == 0. {
                continue;
            }
            if cursor.latest > 0. {
                summary.selected.get_or_insert(sample);
            }
            if cursor.expired > 0. {
                break;
            }
            let timing = sample.timing();
            if range.live == 0. {
                let choice = TimingChoice::Input {
                    intervalMs: sample.interval_ms.unwrap_or(-1.).into(),
                    elapsedMs: sample.work.total().into(),
                    measured: timing.measured,
                    ratio: timing.ratio,
                    previousMeasured: previous.0,
                    previousScore: previous.1,
                }
                .project();
                if choice.choose > 0. {
                    summary.selected = Some(sample);
                    previous = (timing.measured, choice.score);
                }
            }
            let ledger = TimingLedger::Input {
                priorSamples: summary.measured as f64,
                priorLate: summary.missed as f64,
                priorWorstMs: summary.worst_ms_over.into(),
                priorPeak: summary.peak_ratio.into(),
                measured: timing.measured,
                missed: timing.late,
                overMs: timing.overMs,
                ratio: timing.ratio,
                complete: 1.,
                ageMs: cursor.ageMs,
                holdMs: range.peakMs,
            }
            .project();
            summary.measured = ledger.samples as usize;
            summary.missed = ledger.late as usize;
            summary.peak_ratio = ledger.peakRatio as f32;
            summary.worst_ms_over = ledger.worstMsOver as f32;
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
    fn completed_jobs_at_the_cutoff_count_but_future_and_stale_jobs_do_not() {
        let mut lane = Lane::default();
        let at = ms(100_000_000) + Duration::from_nanos(127);
        let edge = at - ms(2000);
        for (end, cost) in [
            (edge - Duration::from_nanos(1), 100),
            (edge, 20),
            (at, 3),
            (at + Duration::from_nanos(1), 200),
        ] {
            lane.record(end, Measurement::job(sample(cost), ms(10)));
        }
        let summary = lane.summary(at, Window::default());
        assert_eq!((summary.measured, summary.missed), (2, 1));
        assert_eq!(summary.selected.unwrap().work.total(), 20.);
        let live = Window {
            bars_ms: 0,
            hold_ms: 0,
        };
        let stale = lane.summary(at + ms(3000), live);
        assert_eq!(stale.measured, 0);
        assert_eq!(stale.selected.unwrap().work.total(), 200.);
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
        assert_eq!(worst.worst_ms_over, 4.);
        assert_eq!(worst.peak_ratio, 0.);
        let live = Window {
            bars_ms: 0,
            hold_ms: 2000,
        };
        let current = lane.summary(ms(4), live);
        assert_eq!(current.selected.unwrap().work.total(), 4.);
        assert_eq!(current.peak_ratio, 1.8);
        assert_eq!(live.project().peakSeconds, 2.);
        assert_eq!(lane.summary(ms(2002), live).peak_ratio, 1.8);
        assert_eq!(lane.summary(ms(2003), live).peak_ratio, 0.2);
        assert_eq!(lane.summary(ms(2300), live).peak_ratio, 0.);
    }

    #[test]
    fn timed_work_wins_over_longer_on_demand_jobs_and_the_latest_tie_wins() {
        let mut lane = Lane::default();
        lane.record(ms(1), Measurement::job(sample(1), ms(1)));
        lane.record(ms(2), Measurement::job(sample(3), ms(3)));
        lane.record(ms(3), Measurement::job(sample(200), ms(0)));
        let summary = lane.summary(ms(3), Window::default());
        assert_eq!((summary.measured, summary.missed), (2, 0));
        assert_eq!(summary.selected.unwrap().work.total(), 3.);
        assert_eq!(summary.selected.unwrap().timing().atLimit, 1.);
        assert!(!summary.late());
        let latest = lane.summary(
            ms(3),
            Window {
                bars_ms: 0,
                hold_ms: 0,
            },
        );
        assert_eq!(latest.selected.unwrap().work.total(), 200.);
        assert_eq!(latest.peak_ratio, 0.);
        assert_eq!(
            Measurement::job(Work::default(), ms(0)).share(Phase::Solve),
            0.
        );
    }

    #[test]
    fn dock_margin_survives_drag_and_viewport_resize() {
        let position = |view_width, left, top| {
            TimingPanel {
                viewWidth: view_width,
                viewHeight: 300.,
                width: 200.,
                height: 200.,
                left,
                top,
                stepX: 0.,
                stepY: 0.,
                docked: 1.,
            }
            .project()
        };
        let resting = position(480., 0., 0.);
        let moved = position(980., 20., -200.);
        assert_eq!((resting.x, resting.y), (12., 76.));
        assert_eq!((moved.x, moved.y), (0., 90.));
    }

    #[test]
    fn rates_and_peak_use_the_browser_projection() {
        let rates = TimingRates {
            frameCount: 10.,
            gapTotalMs: 250.,
            stateCount: 2.,
            spanMs: 250.,
            advanceSeconds: 0.5,
            online: 0.,
        }
        .project();
        assert_eq!((rates.fps, rates.updates, rates.pace), (40., 8., 2.));
        let peak = TimingPeak {
            ratio: 1.2,
            limitPercent: 99.,
        }
        .project();
        assert_eq!(
            (peak.percent, peak.marker, peak.visible, peak.atLimit),
            (120., 99., 1., 1.)
        );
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
        assert!(
            RANGES
                .iter()
                .all(|r| r.duration_ms <= TIMELINE.retention_ms)
        );
        assert!(RANGES.iter().any(|r| r.duration_ms == TIMELINE.initial_ms));
        assert_eq!(RANGES.iter().filter(|r| r.duration_ms == 0).count(), 1);
        for (i, style) in PHASES.iter().enumerate() {
            assert_eq!(style.phase as usize, i);
            assert!(style.color <= 0xffffff);
            assert!(!style.label.is_empty());
        }
    }
}
