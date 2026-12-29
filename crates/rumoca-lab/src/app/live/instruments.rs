//! Keep display timing separate from solver deadlines.
use super::widgets::Skin;
use crate::{
    actions::{Id, Phase},
    timing::{Measurement, Timeline, Window, Work},
};
use web_time::Instant;

#[derive(Default)]
pub(in crate::app) struct Meter {
    origin: Option<Instant>,
    previous: Option<Instant>,
    started: Option<Instant>,
    simulation: f64,
    timeline: Timeline,
    frozen: bool,
    window: Window,
}

impl Meter {
    pub fn restart(&mut self) {
        *self = Self::default();
    }

    pub fn observe(&mut self, simulation: f64, samples: Vec<Measurement>) {
        let now = Instant::now();
        let stamp = now.duration_since(*self.origin.get_or_insert(now));
        self.started = Some(now);
        self.simulation = simulation;
        for sample in samples {
            self.timeline.history.jobs.record(stamp, sample);
        }
    }

    pub fn presented(&mut self) {
        let now = Instant::now();
        let Some(last) = self.previous.replace(now) else {
            return;
        };
        let (Some(origin), Some(started)) = (self.origin, self.started.take()) else {
            return;
        };
        let mut work = Work::default();
        work.record(Phase::Graphics, now.duration_since(started));
        self.timeline.history.frames.record(
            now.duration_since(origin),
            Measurement::frame(work, now.duration_since(last)),
        );
    }

    pub(super) fn show(&mut self, ui: &mut egui::Ui, skin: Skin) {
        let now = self.origin.map(|x| x.elapsed()).unwrap_or_default();
        let [frame, solver] = self.timeline.summaries(now, self.window);
        skin.text(
            ui,
            format!("Simulation   {:.2} s", self.simulation),
            skin.theme.text,
        );
        for (name, lane) in [("Display", frame), ("Solver", solver)] {
            skin.text(ui, name, skin.theme.accent);
            skin.text(ui, lane.timing(), skin.theme.text);
            skin.text(ui, lane.breakdown(), skin.theme.muted);
        }
        let buttons = skin.strip(ui, 2);
        if skin
            .button_at(
                ui,
                buttons[0],
                &Id::Freeze.caption(self.frozen),
                self.frozen,
            )
            .clicked()
        {
            self.frozen = !self.frozen;
            self.timeline.freeze(now, self.frozen);
        }
        if skin
            .button_at(ui, buttons[1], Id::Clear.widget().label, false)
            .clicked()
        {
            self.restart();
        }
        if skin.button(ui, &format!("Window    {} ms", self.window.bars_ms), false) {
            self.window.bars_ms = Window::next(self.window.bars_ms);
        }
    }
}
