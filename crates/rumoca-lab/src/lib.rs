//! Host gestures and readouts exported by Rumoca.GUI.
#[cfg(feature = "window")]
pub mod app;
#[cfg(feature = "display-store")]
pub mod appearance;
#[cfg(feature = "local")]
mod player;
#[cfg(feature = "local")]
pub use player::Player;
mod motion;
pub use motion::Tachometers;
mod pacing;
pub use pacing::StepPacer;
pub mod actions;
pub mod audio;
pub mod chart;
pub mod deck;
pub mod earth;
pub mod environment;
pub mod forecast;
#[cfg(feature = "scene")]
pub mod scene;
pub mod water;
pub const UI_FONT: &[u8] = include_bytes!("../../../assets/fonts/LiberationSans-Regular.ttf");
pub mod gamepad;
#[cfg(all(feature = "hardware", not(target_arch = "wasm32")))]
pub mod hardware;
mod generated {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/generated/mod.rs"
    ));
}
pub mod instances;
mod limits;
mod outputs;
pub mod paths;
/// Catalog decisions projected from Rumoca.GUI.Placement.
pub mod placement {
    pub use crate::deck::instruments::{
        CameraAccess::Input as CameraAccess, CameraMenu::Input as CameraMenu,
        LaunchChoice::Input as LaunchChoice, LaunchTarget::Input as LaunchTarget, SCENARIO, SPAWN,
        TagRule::Input as TagRule, VariantChoice::Input as VariantChoice,
    };
}
pub use outputs::{OutputQuery, Outputs, Sample};
pub mod instruments;
mod projection;
pub mod scenery;
mod shortcuts;
mod takeover;
pub mod timing;
pub mod traffic;
pub use shortcuts::{Chord, Shortcut};

pub trait Buttons {
    fn held(&self, code: &str) -> bool;
    fn tapped(&self, code: &str) -> bool;
    fn pressure(&self, _code: &str) -> f64 {
        0.
    }
}

use std::fmt::Write;

#[derive(Clone, Copy)]
enum Gesture {
    Toggle,
    Axis,
    Ramp,
    Lever,
    Select,
    Hold,
    Count,
    Trim,
}

#[derive(Clone, Copy)]
struct Key(&'static str);

impl Key {
    fn code(&self) -> &'static str {
        self.0.strip_prefix("Shift+").unwrap_or(self.0)
    }
    fn shifted(&self) -> bool {
        self.0.starts_with("Shift+")
    }
    fn enabled(&self, keys: &impl Buttons) -> bool {
        !self.0.is_empty() && (!self.shifted() || Self::shift_down(keys))
    }
    fn shift_down(keys: &impl Buttons) -> bool {
        ["ShiftLeft", "ShiftRight"]
            .iter()
            .any(|key| keys.held(key) || keys.tapped(key))
    }
    fn held(&self, keys: &impl Buttons) -> bool {
        self.enabled(keys) && (keys.held(self.code()) || keys.tapped(self.code()))
    }
    fn tapped(&self, keys: &impl Buttons) -> bool {
        self.enabled(keys) && keys.tapped(self.code())
    }
    fn label(&self) -> &str {
        match self.code() {
            "ShiftLeft" | "ShiftRight" => "Shift",
            key => key
                .strip_prefix("Key")
                .or_else(|| key.strip_prefix("Arrow"))
                .or_else(|| key.strip_prefix("Digit"))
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
    bank: &'static str,
    show_in_telemetry: bool,
    options: &'static [&'static str],
    override_axis: Option<f64>,
    key: Key,
    negative_key: Key,
    alternate: Key,
    negative_alternate: Key,
    latch: Key,
    latch_label: &'static str,
    pad_latch: Key,
    positive_left: bool,
    endpoints: [&'static str; 2],
    requires_input: &'static str,
    inhibited_by: &'static str,
    confirmed_by: &'static str,
    display_unit: &'static str,
    gain: f64,
    shift_boost: bool,
    key_gain: f64,
    limit: f64,
    neutral: f64,
    initial_readout: &'static str,
    parked: bool,
    latched: bool,
    held_for: f64,
    value: f64,
}

impl Control {
    fn reset(&mut self) {
        self.override_axis = None;
        self.latched = self.parked;
        self.held_for = 0.;
        self.value = if self.parked { 1. } else { self.neutral };
    }
    fn keys_for(&self, transmitter: Option<gamepad::Transmitter>) -> [Key; 2] {
        if let Some(t) = transmitter
            && let Some(i) = t.axes.iter().position(|axis| *axis == self.id)
        {
            return [Key(t.positive[i]), Key(t.negative[i])];
        }
        [self.key, self.negative_key]
    }

    fn select(&mut self, keys: &impl Buttons) {
        let advance = self.key.tapped(keys) || self.alternate.tapped(keys);
        let reverse = self.negative_key.tapped(keys) || self.negative_alternate.tapped(keys);
        if advance || reverse {
            self.value = actions::selector_step(self.value, self.options.len(), advance, reverse);
        }
    }

    fn sample(
        &mut self,
        keys: &impl Buttons,
        shift: bool,
        pad_trim: bool,
        transmitter: Option<gamepad::Transmitter>,
        dt: f64,
    ) {
        let [key, negative_key] = self.keys_for(transmitter);
        let positive = key.held(keys) || self.alternate.held(keys);
        let direction = f64::from(positive)
            - f64::from(negative_key.held(keys) || self.negative_alternate.held(keys));
        let analog = keys.pressure(self.alternate.0) - keys.pressure(self.negative_alternate.0);
        let axis = if pad_trim && self.alternate.0.starts_with("PadRight") {
            0.
        } else {
            analog
        };
        let direction = self.demand(direction, axis, keys);
        let tap = key.tapped(keys) || self.alternate.tapped(keys);
        self.value = match self.gesture {
            Gesture::Toggle | Gesture::Count if tap => self.press(false),
            Gesture::Hold => {
                let latch_tap = self.latch.tapped(keys) || self.pad_latch.tapped(keys);
                if tap || latch_tap {
                    self.latched = self.press(latch_tap) > 0.;
                }
                f64::from(self.latched || positive)
            }
            Gesture::Ramp => (self.value + direction * self.gain * dt).clamp(0., self.limit),
            Gesture::Lever => {
                (self.value + direction * self.gain * dt).clamp(-self.limit, self.limit)
            }
            Gesture::Axis => self.override_axis.unwrap_or_else(|| {
                instruments::axis_command(
                    if shift { 0. } else { direction },
                    self.neutral,
                    self.gain,
                )
            }),
            Gesture::Trim if keys.tapped("PadRightStick") => {
                self.held_for = 0.;
                self.neutral
            }
            Gesture::Trim if pad_trim && !shift => {
                self.held_for = 0.;
                (self.value + analog * self.gain * 12. * dt.max(0.)).clamp(-self.limit, self.limit)
            }
            Gesture::Trim if shift => self.trim(keys, direction, dt),
            Gesture::Trim => {
                self.held_for = 0.;
                self.value
            }
            _ => self.value,
        };
    }
    fn trim(&mut self, keys: &impl Buttons, direction: f64, dt: f64) -> f64 {
        if direction == 0. || keys.tapped("Home") {
            self.held_for = 0.;
            return if keys.tapped("Home") {
                self.neutral
            } else {
                self.value
            };
        }
        // A tap moves one detent. Auto-repeat follows simulation time so the
        // worker and desktop both handle a held key at any frame rate.
        let held = (direction * self.held_for).max(0.);
        let next = held + dt.max(0.);
        self.held_for = next * direction;
        let repeat = |seconds: f64| ((seconds - 0.25).max(0.) * 10. + 1e-9).floor();
        let ticks = f64::from(held == 0.) + repeat(next) - repeat(held);
        (self.value + ticks * self.gain * direction).clamp(-self.limit, self.limit)
    }
    fn output(&self, automatic: bool) -> f64 {
        let value = if automatic { self.neutral } else { self.value };
        if self.display_unit == "deg" {
            value.to_radians()
        } else {
            value
        }
    }
}

#[derive(Clone)]
pub struct Readout {
    format: Option<instruments::Format>,
    bank: &'static str,
    pub output_name: &'static str,
    fallback: Option<f64>,
    label: &'static str,
    hide_when_zero: bool,
    annunciator: bool,
    precision: usize,
    pub respawn_delay: f64,
    rotation: Option<motion::Rotation>,
    factor: f64,
    display_unit: &'static str,
}

#[derive(Default, Clone)]
pub struct Panel {
    transmitter: Option<gamepad::Transmitter>,
    plot: chart::Plot,
    points: &'static [chart::Point],
    pub instances: &'static [instances::Set],
    pub pages: &'static [instruments::Page],
    pub paths: &'static [paths::Set],
    pub wake: Option<water::Source>,
    manual_axes: &'static [takeover::ManualAxis],
    guard: limits::Guard,
    pub audio: &'static [audio::Emitter],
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
        self.plot.connect(names)?;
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
        self.validate_points()?;
        self.validate_manual_axes()?;
        for path in self.paths {
            if !path.layer.is_empty() && actions::inspection_layer(path.layer).is_none() {
                return Err(format!(
                    "Unknown inspection layer {} in {}",
                    path.layer, path.caption
                ));
            }
        }
        for (i, c) in self.controls.iter().enumerate() {
            if let Some(reference) = [c.requires_input, c.inhibited_by]
                .into_iter()
                .find(|id| !id.is_empty() && !self.controls.iter().any(|d| d.id == *id))
            {
                return Err(format!("Unknown dependency {reference} in {}", c.id));
            }
            if !c.confirmed_by.is_empty()
                && !self
                    .readouts
                    .iter()
                    .any(|r| r.output_name == c.confirmed_by)
            {
                return Err(format!(
                    "Unknown confirmation {} in {}",
                    c.confirmed_by, c.id
                ));
            }
            if matches!(c.gesture, Gesture::Select)
                && (c.options.is_empty()
                    || c.neutral.fract() != 0.
                    || !(0. ..c.options.len() as f64).contains(&c.neutral))
            {
                return Err(format!("Invalid options for {}", c.id));
            }
            if self.controls[..i].iter().any(|d| d.id == c.id) || c.limit < 0. {
                return Err(format!("Invalid control {}", c.id));
            }
        }
        for emitter in self.audio {
            emitter.validate(self.readouts)?;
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
                    &c.pad_latch,
                ]
            })
            .flat_map(|key| match key.shifted() {
                true => [key.code(), "ShiftLeft", "ShiftRight"],
                false => [key.code(), "", ""],
            })
            .chain(self.manual_axes.iter().map(|a| a.maximum_key))
            .chain(
                self.transmitter()
                    .into_iter()
                    .flat_map(|t| t.positive.into_iter().chain(t.negative)),
            )
            .filter(|code| !code.is_empty())
    }
    /// Seed each launch once. A reset restores that same configuration.
    pub fn initialize(&mut self, values: &[f64]) -> Result<(), &'static str> {
        let initial = self.sample(values)?.readouts;
        for control in &mut self.controls {
            let name = if control.initial_readout.is_empty() {
                if !matches!(control.gesture, Gesture::Toggle) {
                    continue;
                }
                control.id
            } else {
                control.initial_readout
            };
            let Some(index) = self.readouts.iter().position(|r| r.output_name == name) else {
                if control.initial_readout.is_empty() {
                    continue;
                }
                return Err("Missing initial control readout");
            };
            let value = initial[index];
            match control.gesture {
                Gesture::Toggle if !control.parked => control.neutral = control.switch_start(value),
                Gesture::Toggle | Gesture::Hold => {
                    control.parked = control.switch_start(value) > 0.
                }
                Gesture::Ramp => control.neutral = value.clamp(0., control.limit),
                _ => return Err("Unsupported initial control gesture"),
            }
        }
        self.reset();
        self.follow_automatic(initial);
        self.guard.observe(self.readouts, initial);
        Ok(())
    }

    pub fn reset(&mut self) {
        self.guard.reset();
        self.plot.reset();
        for c in &mut self.controls {
            c.reset();
        }
    }
    /// Cockpit switches and keyboard shortcuts share the same interlocks.
    pub fn set_switch(&mut self, id: &str, on: bool) -> Result<(), String> {
        let Some(control) = self
            .controls
            .iter_mut()
            .find(|c| c.id == id && matches!(c.gesture, Gesture::Toggle))
        else {
            return Err(format!("Unknown switch {id}"));
        };
        if (control.value > 0.5) != on && !self.guard.reject(id, on) {
            control.value = f64::from(on);
        }
        Ok(())
    }

    fn active(&self, id: &str) -> bool {
        self.controls.iter().any(|c| c.id == id && c.value != 0.)
    }
    pub fn update(&mut self, keys: &impl Buttons, dt: f64) -> bool {
        let trim = self
            .controls
            .iter()
            .any(|c| matches!(c.gesture, Gesture::Trim));
        let shift = trim && Key::shift_down(keys);
        let pad_trim = trim && (keys.held("PadDown") || keys.tapped("PadDown"));
        if !shift && keys.tapped("Home") {
            self.reset();
            return true;
        }
        self.guard.advance(dt);
        // Adopt a newly selected layout in the same sample as the selector tap.
        for c in self
            .controls
            .iter_mut()
            .filter(|c| matches!(c.gesture, Gesture::Select))
        {
            c.select(keys);
        }
        let transmitter = self.active_transmitter();
        for c in self
            .controls
            .iter_mut()
            .filter(|c| !matches!(c.gesture, Gesture::Select))
        {
            let old = c.value;
            c.sample(keys, shift, pad_trim, transmitter, dt);
            if matches!(c.gesture, Gesture::Toggle)
                && c.value != old
                && self.guard.reject(c.id, c.value > 0.5)
            {
                c.value = old;
            }
        }
        self.take_over_keys(keys);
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
            if c.value == 0. || (c.requires_input.is_empty() && c.inhibited_by.is_empty()) {
                continue;
            }
            let command = self
                .gate(c.value, c.requires_input, c.inhibited_by, None, &[])
                .command;
            if command != c.value {
                self.controls[i].value = command;
                changed = true;
            }
        }
        changed
    }
    pub fn inputs(&self) -> Vec<(String, f64)> {
        self.controls
            .iter()
            .map(|c| (c.id.to_owned(), c.output(self.follows_automatic(c.id))))
            .chain(self.plot.inputs())
            .collect()
    }
    /// A terminal readout latches the last physical pose until the next launch.
    pub fn respawn_at(&self, values: &[f64]) -> Option<f64> {
        outputs::respawn_at(self.readouts, values)
    }

    pub fn message(&self, values: &[f64], time: f64) -> (String, bool) {
        if let Some(deadline) = self.respawn_at(values) {
            let remaining = (deadline - time).max(0.).ceil();
            return (
                format!("Destroyed | Respawning in {remaining:.0} s"),
                time >= deadline,
            );
        }
        (self.status(values, time), false)
    }

    fn status(&self, values: &[f64], time: f64) -> String {
        let mut out = String::new();
        for (item, x) in self.readouts.iter().zip(values) {
            if !item.bank.is_empty()
                || item.label.is_empty()
                || item.rotation.is_some()
                || (item.hide_when_zero && x.abs() < 1e-9)
            {
                continue;
            }
            if item.annunciator {
                if *x > 0. {
                    let _ = write!(out, "{}   ", item.label);
                }
                continue;
            }
            let space = match item.display_unit {
                "" | "%" => "",
                _ => " ",
            };
            let magnitude = instruments::reading(*x, item.factor);
            let _ = write!(
                out,
                "{} {:.*}{space}{}   ",
                item.label,
                item.precision,
                if magnitude.abs() < 0.5 * 10f64.powi(-(item.precision as i32)) {
                    0.
                } else {
                    magnitude
                },
                item.display_unit
            );
        }
        let _ = write!(out, "{time:.1} s");
        self.write_summary(&mut out, values);
        for control in &self.controls {
            if matches!(control.gesture, Gesture::Trim) && control.value.abs() > 1e-9 {
                let _ = write!(
                    out,
                    "\n{} {:+.1} {}",
                    control.label, control.value, control.display_unit
                );
            }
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

    #[cfg(feature = "scene")]
    #[test]
    fn every_controllable_pack_entity_binds_an_interactive_panel_and_sound() {
        let entities = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../modelica/packs/RumPakStd/Entities");
        for entry in std::fs::read_dir(entities).unwrap() {
            let folder = entry.unwrap().path();
            let manifest = folder.join("model.json");
            if !manifest.is_file() {
                continue;
            }
            let model: serde_json::Value =
                serde_json::from_slice(&std::fs::read(manifest).unwrap()).unwrap();
            let Some(tags) = model["tags"].as_array() else {
                continue;
            };
            if tags.iter().any(|tag| tag == "Controllable") {
                let id = folder.file_name().unwrap().to_str().unwrap();
                let session = model["sessionModel"].as_str().unwrap_or_default();
                assert!(folder.join(format!("{session}.mo")).is_file(), "{id}");
                let panel = Panel::for_entity(id).unwrap();
                assert!(panel.keys().next().is_some(), "{id}");
                assert!(!panel.audio.is_empty(), "{id}");
            }
        }
    }

    #[test]
    fn microduck_drives_each_head_servo_and_releases_to_stand() {
        let mut panel = Panel::for_entity("Microduck").unwrap();
        let names = ["neck", "pitch", "turn", "roll", "bill"];
        panel.connect(&names.map(str::to_string)).unwrap();
        for keys in [
            ["KeyW", "ArrowUp", "KeyA", "KeyQ", "KeyB"],
            ["KeyW", "PadRightUp", "PadRightLeft", "KeyQ", "PadA"],
        ] {
            panel.update(&QuickTap(&keys), 0.02);
            let frame = panel.inputs();
            for name in names {
                assert!(frame.iter().any(|(input, v)| input == name && *v == 1.));
            }
            panel.update(&QuickTap(&[]), 0.02);
            assert!(panel.inputs().iter().all(|(_, value)| *value == 0.));
        }
    }

    #[test]
    fn humanoid_keyboard_and_pad_drive_the_same_walking_inputs() {
        check_walk_inputs("UnitreeG1", &["stride", "turn", "brisk", "crouch"]);
        check_walk_inputs("AgibotA3Ultra", &["stride", "turn", "brisk"]);
    }

    fn check_walk_inputs(entity: &str, names: &[&str]) {
        let mut panel = Panel::for_entity(entity).unwrap();
        panel
            .connect(&names.iter().map(|s| s.to_string()).collect::<Vec<_>>())
            .unwrap();
        for (keys, expected) in [
            (["KeyW", "KeyA", "ShiftLeft"], [1., 1., 1., 0.]),
            (["PadLeftUp", "PadLeftLeft", "PadA"], [1., 1., 1., 0.]),
            (["KeyS", "KeyD", "KeyC"], [-1., -1., 0., 1.]),
            (["PadLeftDown", "PadLeftRight", "PadB"], [-1., -1., 0., 1.]),
        ] {
            panel.update(&QuickTap(&keys), 0.02);
            let inputs = panel.inputs();
            for (id, value) in names.iter().zip(expected) {
                assert!(inputs.contains(&(id.to_string(), value)), "{keys:?} {id}");
            }
            panel.update(&QuickTap(&[]), 0.02);
            assert!(panel.inputs().iter().all(|(_, value)| *value == 0.));
        }
    }

    #[test]
    fn vehicle_shortcuts_never_share_a_session_action() {
        for id in generated::ENTITIES {
            let panel = Panel::for_entity(id).unwrap();
            for key in panel.keys() {
                assert_eq!(
                    crate::actions::Id::key_binding(key),
                    None,
                    "{id} uses session key {key}"
                );
            }
        }
    }

    #[test]
    fn a_selector_key_cannot_also_move_a_control() {
        for id in generated::ENTITIES {
            let panel = Panel::for_entity(id).unwrap();
            for control in &panel.controls {
                if !matches!(control.gesture, Gesture::Select) {
                    continue;
                }
                for key in [&control.key, &control.alternate] {
                    if !key.0.is_empty() {
                        assert_eq!(
                            panel.keys().filter(|code| *code == key.code()).count(),
                            1,
                            "{id}.{} shares {}",
                            control.id,
                            key.0
                        );
                    }
                }
            }
        }
    }

    fn profile() -> Panel {
        let mut panel = Panel::for_entity("F16").unwrap();
        panel.reset();
        panel
    }

    #[test]
    fn flight_switches_replay_the_browser_cockpit_commands() {
        type Signals = std::collections::BTreeMap<String, f64>;
        #[derive(serde::Deserialize)]
        struct Event(String, Signals, #[serde(default)] Signals);
        let mut panel = profile();
        let events: Vec<Event> = serde_json::from_str(include_str!(
            "../../../packages/lab/test/flight-commands.json"
        ))
        .unwrap();
        let readouts = panel.readouts;
        let slot = |name: &str| readouts.iter().position(|r| r.output_name == name).unwrap();
        for Event(key, expected, sample) in events {
            let mut readings = vec![0.; readouts.len()];
            for (name, value) in sample {
                readings[slot(&name)] = value;
            }
            panel.feedback(&mut readings);
            panel.update(&QuickTap(&[&key]), 0.02);
            panel.feedback(&mut readings);
            let commands = panel.inputs().into_iter().collect::<Signals>();
            for (name, value) in expected {
                let actual = commands
                    .get(&name)
                    .copied()
                    .unwrap_or_else(|| readings[slot(&name)]);
                assert_eq!(actual, value, "{key} expected {name}");
            }
        }
    }

    #[test]
    fn high_speed_switch_attempts_are_discarded_and_warn_once_per_press() {
        let mut panel = profile();
        let slot = |name: &str| {
            panel
                .readouts
                .iter()
                .position(|r| r.output_name == name)
                .unwrap()
        };
        let (cas, mach, warning, load) = (
            slot("calibratedAirspeed"),
            slot("mach"),
            slot("overSpeedAlert"),
            slot("wheelLoad"),
        );
        let mut values = vec![0.; panel.readouts.len()];
        values[load] = 80_000.;
        panel.feedback(&mut values);
        panel.update(&QuickTap(&["KeyG"]), 0.02);
        assert!(panel.active("gearCommand"));
        assert_eq!(values[warning], 0.);
        values[load] = 0.;
        values[cas] = 175.;
        panel.feedback(&mut values);
        panel.update(&QuickTap(&["KeyG"]), 0.02);
        assert!(!panel.active("gearCommand"));
        for (i, key) in ["KeyG", "PadY", "KeyC", "PadX"].iter().enumerate() {
            panel.update(&QuickTap(&[key]), 0.02);
            values[warning] = 0.;
            panel.feedback(&mut values);
            assert_eq!(values[warning], 2. + i as f64);
            assert!(!panel.active("gearCommand") && !panel.active("canopyCommand"));
        }
        values[cas] = 140.;
        values[mach] = 0.71;
        panel.feedback(&mut values);
        panel.set_switch("gearCommand", true).unwrap();
        assert!(!panel.active("gearCommand"));
        values[mach] = 0.4;
        panel.feedback(&mut values);
        assert_eq!(values[warning], 6.);
        assert!(!panel.active("gearCommand"));
        panel.set_switch("gearCommand", true).unwrap();
        assert!(panel.active("gearCommand"));
        panel.update(&QuickTap(&[]), 2.1);
        values[warning] = 0.;
        values[cas] = 35.;
        panel.feedback(&mut values);
        assert_eq!(values[warning], 0.);
        assert!(!panel.active("canopyCommand"));
        panel.set_switch("canopyCommand", true).unwrap();
        assert!(panel.active("canopyCommand"));
        values[cas] = 43.;
        panel.feedback(&mut values);
        panel.update(&QuickTap(&["KeyC"]), 0.02);
        assert!(!panel.active("canopyCommand"));
    }

    #[test]
    fn parked_hold_releases_when_the_momentary_control_is_released() {
        for key in ["PadA", "Space"] {
            let mut panel = profile();
            assert!(panel.active("brakeCommand"));
            panel.update(&QuickTap(&[key]), 0.02);
            panel.update(&QuickTap(&[]), 0.02);
            assert!(!panel.active("brakeCommand"));
            panel.update(&QuickTap(&["KeyB"]), 0.02);
            assert!(panel.active("brakeCommand"));
        }
    }

    #[test]
    fn approach_starts_powered_and_unlocked_after_respawn() {
        let mut panel = profile();
        let mut frame = vec![0.; 7 + panel.readouts.len()];
        let throttle = panel
            .readouts
            .iter()
            .position(|r| r.output_name == "throttle")
            .unwrap();
        frame[7 + throttle] = 0.125;
        panel.initialize(&frame).unwrap();
        panel.set_switch("engineCutoffCommand", true).unwrap();
        panel.reset();
        assert!(!panel.active("engineCutoffCommand"));
        assert!(!panel.active("brakeCommand"));
        assert!(
            panel
                .inputs()
                .iter()
                .any(|(id, value)| id == "throttle" && *value == 0.125)
        );
    }

    #[test]
    fn cockpit_switches_match_the_keyboard_state() {
        let mut panel = profile();
        panel.set_switch("positionLightCommand", false).unwrap();
        assert!(!panel.active("positionLightCommand"));
        panel.reset();
        assert!(panel.active("positionLightCommand"));
        assert!(panel.set_switch("throttle", true).is_err());
    }

    fn rdd2_panel_frame(panel: &Panel) -> (Vec<String>, Vec<f64>) {
        let outputs = panel.outputs(true, 0).query(None).unwrap();
        let mut values = vec![0.; outputs.names.len()];
        outputs.split_instances(&mut values);
        outputs.split_paths(&mut values).unwrap();
        assert!(panel.sample(&values).unwrap().links.is_empty());
        (outputs.names, values)
    }

    #[test]
    fn rdd2_shows_battery_fraction_as_percent() {
        let panel = Panel::for_entity("Rdd2").unwrap();
        let (outputs, mut values) = rdd2_panel_frame(&panel);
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
    fn rdd2_flight_gauges_read_voltage_and_received_power() {
        let panel = Panel::for_entity("Rdd2").unwrap();
        let (outputs, mut values) = rdd2_panel_frame(&panel);
        let index = |name| outputs.iter().position(|id| id == name).unwrap();
        values[index("batteryVoltage")] = 16.786;
        values[index("baseStationRssi")] = -43.7;
        let sample = panel.sample(&values).unwrap();
        let gauges = panel.instruments().gauges;
        for (label, expected) in [
            ("Battery voltage", "16.8 V"),
            ("Base station RSSI", "-44 dBm"),
        ] {
            let gauge = gauges.iter().find(|g| g.label == label).unwrap();
            assert_eq!(gauge.bank, "Flight");
            assert_eq!(gauge.text(sample.readouts[gauge.index]), expected);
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
            panel.update(&QuickTap(&["ShiftLeft", "KeyC"]), 0.02);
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
    fn dpad_trim_is_analog_and_reset_only_centres_the_trims() {
        struct Pad(bool);
        impl Buttons for Pad {
            fn held(&self, k: &str) -> bool {
                k == "PadDown"
            }
            fn tapped(&self, k: &str) -> bool {
                self.0 && k == "PadRightStick"
            }
            fn pressure(&self, k: &str) -> f64 {
                match k {
                    "PadRightDown" => 0.5,
                    "PadRightLeft" => 1.,
                    "PadLeftRight" => 0.25,
                    _ => 0.,
                }
            }
        }
        for fps in [30, 60, 120] {
            let mut panel = profile();
            for _ in 0..fps {
                assert!(!panel.update(&Pad(false), 1. / f64::from(fps)));
            }
            let angle = |panel: &Panel, name: &str| {
                panel
                    .inputs()
                    .iter()
                    .find(|(k, _)| k == name)
                    .unwrap()
                    .1
                    .to_degrees()
            };
            for (k, v) in [
                ("aileronTrim", 1.2),
                ("elevatorTrim", -0.6),
                ("rudderCommand", -2.),
                ("rudderTrim", 0.),
                ("aileronCommand", 0.),
                ("elevatorCommand", -0.7588),
            ] {
                assert!((angle(&panel, k) - v).abs() < 1e-8, "{k}");
            }
            assert!(!panel.update(&Pad(true), 0.02));
            for k in ["elevatorTrim", "aileronTrim", "rudderTrim"] {
                assert_eq!(angle(&panel, k), 0.);
            }
        }
    }

    #[test]
    fn shift_trim_repeats_in_simulation_time_and_neutralizes_the_stick() {
        struct Held;
        impl Buttons for Held {
            fn held(&self, key: &str) -> bool {
                matches!(key, "ShiftRight" | "ArrowDown" | "ArrowLeft" | "KeyD")
            }
            fn tapped(&self, _: &str) -> bool {
                false
            }
        }
        for frames in [20, 50, 120] {
            let mut panel = profile();
            for _ in 0..frames {
                panel.update(&Held, 1. / f64::from(frames));
            }
            let inputs = panel.inputs();
            let angle = |name: &str| {
                inputs
                    .iter()
                    .find(|(id, _)| id == name)
                    .unwrap()
                    .1
                    .to_degrees()
            };
            for (key, expected) in [
                ("aileronTrim", 0.8),
                ("rudderTrim", -0.8),
                ("elevatorTrim", -0.8),
                ("aileronCommand", 0.),
                ("rudderCommand", 0.),
                ("elevatorCommand", -0.7588),
            ] {
                assert!((angle(key) - expected).abs() < 1e-6, "{key} at {frames} Hz");
            }
            assert!(panel.status(&[], 1.).contains("Pitch trim -0.8"));
            panel.update(&QuickTap(&[]), 0.01);
            panel.update(&QuickTap(&["ShiftLeft", "ArrowUp"]), 0.01);
            assert!(panel.status(&[], 1.).contains("Pitch trim -0.7"));
            panel.update(&Held, 10.);
            assert!(panel.status(&[], 11.).contains("Pitch trim -5.0"));
            panel.update(&QuickTap(&["ShiftLeft", "Home"]), 0.01);
            assert!(!panel.status(&[], 11.).contains("Pitch trim"));
        }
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
