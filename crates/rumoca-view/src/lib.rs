//! Host gestures and readouts exported by Rumoca.GUI.
#[cfg(feature = "window")]
pub mod app;
#[cfg(feature = "local")]
mod player;
#[cfg(feature = "local")]
pub use player::Player;
mod motion;
pub use motion::Tachometers;
mod pacing;
pub use pacing::StepPacer;
pub mod actions;
pub mod chart;
pub const UI_FONT: &[u8] = include_bytes!("../../../assets/fonts/LiberationSans-Regular.ttf");
mod generated;
mod outputs;
pub use outputs::{Outputs, Sample};
pub mod scenery;
mod shortcuts;
pub mod timing;
pub use shortcuts::{Chord, Shortcut};

pub trait Buttons {
    fn held(&self, code: &str) -> bool;
    fn tapped(&self, code: &str) -> bool;
}

use std::fmt::Write;

#[derive(Clone, Copy)]
enum Gesture {
    Toggle,
    Axis,
    Ramp,
    Hold,
    Count,
    Trim,
}

#[derive(Clone)]
struct Key(&'static str);

impl Key {
    fn held(&self, keys: &impl Buttons) -> bool {
        !self.0.is_empty() && (keys.held(self.0) || keys.tapped(self.0))
    }
    fn tapped(&self, keys: &impl Buttons) -> bool {
        !self.0.is_empty() && keys.tapped(self.0)
    }
    fn label(&self) -> &str {
        match self.0 {
            "ShiftLeft" | "ShiftRight" => "Shift",
            key => key
                .strip_prefix("Key")
                .or_else(|| key.strip_prefix("Arrow"))
                .unwrap_or(key),
        }
    }
}

#[derive(Clone)]
struct Control {
    id: &'static str,
    label: &'static str,
    active_label: &'static str,
    optional: bool,
    gesture: Gesture,
    key: Key,
    negative_key: Key,
    alternate: Key,
    negative_alternate: Key,
    latch: Key,
    requires_input: &'static str,
    inhibited_by: &'static str,
    display_unit: &'static str,
    gain: f64,
    limit: f64,
    neutral: f64,
    parked: bool,
    latched: bool,
    value: f64,
}

impl Control {
    fn reset(&mut self) {
        self.latched = self.parked;
        self.value = if self.parked { 1. } else { self.neutral };
    }
    fn sample(&mut self, keys: &impl Buttons, shift: bool, dt: f64) {
        let positive = self.key.held(keys) || self.alternate.held(keys);
        let direction = f64::from(positive)
            - f64::from(self.negative_key.held(keys) || self.negative_alternate.held(keys));
        let tap = self.key.tapped(keys) || self.alternate.tapped(keys);
        if self.latch.tapped(keys) {
            self.latched = !self.latched;
        }
        self.value = match self.gesture {
            Gesture::Toggle if tap => 1. - self.value,
            Gesture::Count if tap => self.value + 1.,
            Gesture::Hold => f64::from(self.latched || positive),
            Gesture::Ramp => (self.value + direction * self.gain * dt).clamp(0., self.limit),
            Gesture::Axis => self.neutral + if shift { 0. } else { direction * self.gain },
            Gesture::Trim if shift && keys.tapped("Home") => self.neutral,
            Gesture::Trim if shift => {
                let delta = f64::from(tap)
                    - f64::from(
                        self.negative_key.tapped(keys) || self.negative_alternate.tapped(keys),
                    );
                (self.value + delta * self.gain).clamp(-self.limit, self.limit)
            }
            _ => self.value,
        };
    }
    fn output(&self) -> f64 {
        if self.display_unit == "deg" {
            self.value.to_radians()
        } else {
            self.value
        }
    }
}

#[derive(Clone)]
pub struct Readout {
    pub output_name: &'static str,
    label: &'static str,
    precision: usize,
    pub respawn_delay: f64,
    rotation: Option<motion::Rotation>,
    factor: f64,
    display_unit: &'static str,
}

#[derive(Default, Clone)]
pub struct Panel {
    controls: Vec<Control>,
    pub readouts: &'static [Readout],
}

impl Panel {
    pub fn for_entity(id: &str) -> Result<Self, String> {
        let mut panel = generated::panel(id)
            .ok_or_else(|| format!("No compiled Rumoca.GUI controls for {id}"))?;
        panel.validate()?;
        panel.reset();
        Ok(panel)
    }

    pub fn connect(&mut self, names: &[String]) -> Result<(), String> {
        self.controls
            .retain(|control| !control.optional || names.iter().any(|name| name == control.id));
        if let Some(missing) = self
            .controls
            .iter()
            .find(|c| !names.iter().any(|name| name == c.id))
        {
            return Err(format!("No control input {}", missing.id));
        }
        self.validate()
    }

    fn validate(&self) -> Result<(), String> {
        for (i, c) in self.controls.iter().enumerate() {
            if let Some(reference) = [c.requires_input, c.inhibited_by]
                .into_iter()
                .find(|id| !id.is_empty() && !self.controls.iter().any(|d| d.id == *id))
            {
                return Err(format!("Unknown dependency {reference} in {}", c.id));
            }
            if self.controls[..i].iter().any(|d| d.id == c.id) || c.limit < 0. {
                return Err(format!("Invalid control {}", c.id));
            }
        }
        for readout in self.readouts {
            if let Some(motion) = readout.rotation
                && (motion.link == 0 || motion.repeats == 0)
            {
                return Err(format!("Invalid tachometer {}", readout.label));
            }
        }
        Ok(())
    }
    pub fn keys(&self) -> impl Iterator<Item = &str> {
        self.controls
            .iter()
            .flat_map(|c| {
                [
                    &c.key,
                    &c.alternate,
                    &c.negative_key,
                    &c.negative_alternate,
                    &c.latch,
                ]
            })
            .map(|k| k.0)
            .filter(|code| !code.is_empty())
    }
    /// A toggle with a matching readout inherits the scenario's initial switch position.
    pub fn initialize(&mut self, values: &[f64]) -> Result<(), &'static str> {
        let initial = self.sample(values)?.readouts;
        for (readout, &value) in self.readouts.iter().zip(initial) {
            if let Some(toggle) = self
                .controls
                .iter_mut()
                .find(|c| matches!(c.gesture, Gesture::Toggle) && c.id == readout.output_name)
            {
                toggle.neutral = f64::from(value > 0.5);
            }
        }
        self.reset();
        Ok(())
    }

    pub fn reset(&mut self) {
        for c in &mut self.controls {
            c.reset();
        }
    }
    fn active(&self, id: &str) -> bool {
        self.controls.iter().any(|c| c.id == id && c.value != 0.)
    }
    pub fn update(&mut self, keys: &impl Buttons, dt: f64) -> bool {
        let shift = ["ShiftLeft", "ShiftRight"]
            .iter()
            .any(|key| keys.held(key) || keys.tapped(key))
            && self
                .controls
                .iter()
                .any(|c| matches!(c.gesture, Gesture::Trim));
        if !shift && keys.tapped("Home") {
            self.reset();
            return true;
        }
        for c in &mut self.controls {
            c.sample(keys, shift, dt);
        }
        for _ in 0..self.controls.len() {
            if !self.resolve_interlocks() {
                break;
            }
        }
        false
    }

    fn resolve_interlocks(&mut self) -> bool {
        let mut changed = false;
        for i in 0..self.controls.len() {
            let c = &self.controls[i];
            let blocked = (!c.requires_input.is_empty() && !self.active(c.requires_input))
                || (!c.inhibited_by.is_empty() && self.active(c.inhibited_by));
            if blocked && c.value != 0. {
                self.controls[i].value = 0.;
                changed = true;
            }
        }
        changed
    }
    pub fn inputs(&self) -> Vec<(String, f64)> {
        self.controls
            .iter()
            .map(|c| (c.id.to_owned(), c.output()))
            .collect()
    }
    pub fn message(&self, values: &[f64], time: f64) -> (String, bool) {
        for (item, &stamp) in self.readouts.iter().zip(values) {
            if item.respawn_delay > 0. && stamp >= 0. {
                let remaining = stamp + item.respawn_delay - time;
                return (
                    format!(
                        "Destroyed | Respawning in {:.0} s",
                        remaining.max(0.).ceil()
                    ),
                    remaining <= 0.,
                );
            }
        }
        (self.status(values, time), false)
    }

    fn status(&self, values: &[f64], time: f64) -> String {
        let mut out = String::new();
        for (item, x) in self.readouts.iter().zip(values) {
            if item.label.is_empty() || item.rotation.is_some() {
                continue;
            }
            let space = match item.display_unit {
                "" | "%" => "",
                _ => " ",
            };
            let _ = write!(
                out,
                "{} {:.*}{space}{}   ",
                item.label,
                item.precision,
                x * item.factor,
                item.display_unit
            );
        }
        let _ = write!(out, "{time:.1} s");
        for control in &self.controls {
            if !control.active_label.is_empty() && control.value > 0. {
                let _ = write!(out, "\n{}", control.active_label);
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct QuickTap<'a>(&'a [&'a str]);

    impl Buttons for QuickTap<'_> {
        fn held(&self, _: &str) -> bool {
            false
        }
        fn tapped(&self, key: &str) -> bool {
            self.0.contains(&key)
        }
    }

    #[test]
    fn all_modelica_panels_bind_by_entity_id() {
        for id in generated::ENTITIES {
            let p = Panel::for_entity(id).unwrap();
            assert_eq!(
                p.inputs(),
                Panel::for_entity(&id.to_ascii_lowercase())
                    .unwrap()
                    .inputs()
            );
            assert!(p.keys().next().is_some(), "Empty controls for {id}");
        }
        assert!(Panel::for_entity("Undefined").is_err());
    }

    fn profile() -> Panel {
        let mut panel = Panel::for_entity("F16").unwrap();
        panel.reset();
        panel
    }

    #[test]
    fn rdd2_shows_battery_fraction_as_percent() {
        let panel = Panel::for_entity("Rdd2").unwrap();
        let outputs = panel.outputs(true, 0).bind(None).unwrap();
        let mut values = vec![0.; outputs.len()];
        let index = |name| outputs.iter().position(|id| id == name).unwrap();
        values[index("impactTime")] = -1.;
        for (fraction, text) in [(1., "100.0%"), (0.625, "62.5%"), (0., "0.0%")] {
            values[index("stateOfCharge")] = fraction;
            let frame = panel.sample(&values).unwrap();
            let (status, respawn) = panel.message(frame.readouts, 0.);
            assert!(status.contains(&format!("Battery {text}")), "{status}");
            assert!(!respawn);
        }
    }

    #[test]
    fn scenario_toggle_is_restored_on_respawn() {
        let mut panel = Panel::for_entity("Rdd2").unwrap();
        for start in [1., 0.] {
            let mut values = vec![0.; 7 + panel.readouts.len()];
            let arm = panel
                .readouts
                .iter()
                .position(|r| r.output_name == "arm")
                .unwrap();
            values[7 + arm] = start;
            panel.initialize(&values).unwrap();
            panel.update(&QuickTap(&["KeyE"]), 0.02);
            assert_eq!(panel.active("arm"), start == 0.);
            panel.reset();
            assert_eq!(panel.active("arm"), start == 1.);
        }
    }

    #[test]
    fn press_and_release_between_samples_moves_once() {
        let mut p = profile();
        let axis = |p: &Panel| {
            p.controls
                .iter()
                .find(|c| c.id == "aileronCommand")
                .unwrap()
                .value
        };
        p.update(&QuickTap(&["ArrowLeft"]), 0.02);
        assert_ne!(axis(&p), 0.);
        p.update(&QuickTap(&[]), 0.02);
        assert_eq!(axis(&p), 0.);
    }

    #[test]
    fn tapping_reset_with_shift_leaves_the_engine_running() {
        let mut p = profile();
        p.update(&QuickTap(&["KeyE", "ShiftLeft", "ArrowUp"]), 0.02);
        assert!(p.active("elevatorTrim"));
        assert!(!p.update(&QuickTap(&["ShiftLeft", "Home"]), 0.02));
        assert!(!p.active("elevatorTrim"));
        assert!(!p.active("engineCutoffCommand"));
        assert!(p.update(&QuickTap(&["Home"]), 0.02));
        assert!(p.active("engineCutoffCommand"));
    }
}
