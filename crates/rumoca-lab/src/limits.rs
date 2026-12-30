//! Edges are evaluated once against a completed frame. A rejected edge is consumed.
use crate::deck::instruments::{CommandCheck, CommandWarning};
use crate::{Panel, Readout};

pub(crate) struct Rule {
    pub command: &'static str,
    pub watch: &'static str,
    pub maximum: f64,
    pub warning: &'static str,
    pub on: bool,
}

#[derive(Default, Clone)]
pub(crate) struct Guard {
    rules: &'static [Rule],
    observed: Vec<Option<f64>>,
    warning: &'static str,
    sequence: f64,
    remaining: f64,
    trigger: f64,
}

impl Guard {
    pub fn new(rules: &'static [Rule]) -> Self {
        Self {
            rules,
            observed: vec![None; rules.len()],
            ..Self::default()
        }
    }
    pub fn reset(&mut self) {
        self.observed.fill(None);
        self.remaining = 0.;
        self.trigger = 0.;
        self.warning = "";
        self.sequence = 0.;
    }
    fn pulse(&mut self, elapsed: f64, activate: bool) {
        let pulse = CommandWarning::Input {
            priorSequence: self.sequence,
            priorRemaining: self.remaining,
            elapsed,
            activate: activate.into(),
        }
        .project();
        self.sequence = pulse.sequence;
        self.remaining = pulse.remaining;
        self.trigger = pulse.trigger;
    }
    pub fn advance(&mut self, dt: f64) {
        if self.trigger > 0. {
            self.pulse(dt, false);
        }
    }
    pub fn observe(&mut self, readouts: &[Readout], values: &[f64]) {
        for (reading, rule) in self.observed.iter_mut().zip(self.rules) {
            *reading = readouts
                .iter()
                .position(|r| r.output_name == rule.watch)
                .and_then(|i| values.get(i))
                .copied()
                .filter(|x| x.is_finite());
        }
    }
    pub fn reject(&mut self, command: &str, on: bool) -> bool {
        for (reading, rule) in self.observed.iter().copied().zip(self.rules) {
            if rule.command != command {
                continue;
            }
            let Some(reading) = reading else {
                continue;
            };
            let check = CommandCheck::Input {
                reading,
                requested: on.into(),
                switchingOn: rule.on.into(),
                maximum: rule.maximum,
            }
            .project();
            if check.rejected <= 0. {
                continue;
            }
            if !rule.warning.is_empty() {
                self.warning = rule.warning;
                self.pulse(0., true);
            }
            return true;
        }
        false
    }
}

impl Panel {
    /// Keep a warning audible long enough to finish. Values above one identify
    /// repeated commands even if no intervening silent frame was displayed.
    pub fn feedback(&mut self, values: &mut [f64]) {
        self.follow_automatic(values);
        self.guard.observe(self.readouts, values);
        if self.guard.trigger > 0.
            && let Some(slot) = self
                .readouts
                .iter()
                .position(|r| r.output_name == self.guard.warning)
                .and_then(|index| values.get_mut(index))
        {
            *slot = self.guard.trigger;
        }
    }
}
