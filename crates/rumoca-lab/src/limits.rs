//! Edges are evaluated once against a completed frame. A rejected edge is consumed.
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
    blocked: Vec<bool>,
    warning: &'static str,
    sequence: u32,
    remaining: f64,
}

impl Guard {
    pub fn new(rules: &'static [Rule]) -> Self {
        Self {
            rules,
            blocked: vec![false; rules.len()],
            ..Self::default()
        }
    }
    pub fn reset(&mut self) {
        self.blocked.fill(false);
        self.remaining = 0.;
        self.warning = "";
        self.sequence = 0;
    }
    pub fn advance(&mut self, dt: f64) {
        self.remaining = (self.remaining - dt).max(0.);
    }
    pub fn observe(&mut self, readouts: &[Readout], values: &[f64]) {
        for (flag, rule) in self.blocked.iter_mut().zip(self.rules) {
            *flag = readouts
                .iter()
                .position(|r| r.output_name == rule.watch)
                .and_then(|i| values.get(i))
                .is_some_and(|x| *x > rule.maximum);
        }
    }
    pub fn reject(&mut self, command: &str, on: bool) -> bool {
        for (blocked, rule) in self.blocked.iter().zip(self.rules) {
            if *blocked && rule.command == command && rule.on == on {
                if !rule.warning.is_empty() {
                    self.warning = rule.warning;
                    self.sequence += 1;
                    self.remaining = 2.;
                }
                return true;
            }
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
        if self.guard.remaining > 0.
            && let Some(slot) = self
                .readouts
                .iter()
                .position(|r| r.output_name == self.guard.warning)
                .and_then(|index| values.get_mut(index))
        {
            *slot = 1. + f64::from(self.guard.sequence);
        }
    }
}
