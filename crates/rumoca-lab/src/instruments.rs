//! Portable, compiled controls and readouts for grouped instrument panels.
use super::{Control, Gesture, Panel};
use crate::actions::LEGEND;
use crate::deck::instruments::{ControlGate, ControlPress, ModifierGain, StickDemand, SwitchStart};
use serde::Serialize;
#[cfg(all(feature = "scene", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod bearing {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/bearing.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod wind_sample {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/wind_sample.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod wind_setting {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/wind_setting.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod axis_command {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/axis_command.rs"
    ));
}

pub(super) fn axis_command(direction: f64, neutral: f64, gain: f64) -> f64 {
    use axis_command as model;
    let mut y = [0.; model::Y_LEN];
    model::refresh_algebraics(0., &mut y, &[direction, 0., neutral, gain])
        .expect("Session.AxisCommand bindings");
    y[model::y_slot("value").unwrap()]
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod readout_scale {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/readout_scale.rs"
    ));
}

pub(super) fn reading(value: f64, factor: f64) -> f64 {
    use readout_scale as model;
    let mut y = [0.; model::Y_LEN];
    model::refresh_algebraics(0., &mut y, &[value, factor]).expect("Session.ReadoutScale bindings");
    y[model::y_slot("reading").unwrap()]
}

impl Control {
    pub(super) fn demand(&self, digital: f64, analog: f64, keys: &impl super::Buttons) -> f64 {
        let gain = if self.key_gain < 1. && digital != 0. {
            let modifier = ModifierGain::Input {
                fast: (self.shift_boost && super::Key::shift_down(keys)).into(),
                fine: 0.,
            };
            (self.key_gain * modifier.project().gain).min(1.)
        } else {
            1.
        };
        StickDemand::Input {
            keyPositive: digital * gain,
            keyNegative: 0.,
            analogPositive: analog,
            analogNegative: 0.,
            gain: 1.,
        }
        .project()
        .demand
    }

    pub(super) fn switch_start(&self, reading: f64) -> f64 {
        SwitchStart::Input {
            initialLevel: if self.parked { 1. } else { self.neutral },
            known: reading.is_finite().into(),
            reading,
        }
        .project()
        .command
    }

    pub(super) fn press(&self, latch_tap: bool) -> f64 {
        let momentary = matches!(self.gesture, Gesture::Hold);
        ControlPress::Input {
            level: if momentary {
                self.latched.into()
            } else {
                self.value
            },
            counting: matches!(self.gesture, Gesture::Count).into(),
            momentary: momentary.into(),
            parked: self.parked.into(),
            latchTap: latch_tap.into(),
        }
        .project()
        .value
    }
}

impl Panel {
    pub(super) fn gate(
        &self,
        level: f64,
        required: &str,
        inhibitor: &str,
        feedback: Option<usize>,
        readings: &[f64],
    ) -> ControlGate::Output {
        let read = |id: &str| {
            if id.is_empty() {
                return 0.;
            }
            self.controls
                .iter()
                .find(|c| c.id == id)
                .map_or(0., |c| c.value)
        };
        let sample = feedback
            .and_then(|i| readings.get(i))
            .copied()
            .filter(|n| n.is_finite());
        ControlGate::Input {
            level,
            hasRequirement: (!required.is_empty()).into(),
            requiredLevel: read(required),
            inhibitorLevel: read(inhibitor),
            hasFeedback: feedback.is_some().into(),
            feedbackKnown: sample.is_some().into(),
            feedback: sample.unwrap_or_default(),
        }
        .project()
    }

    /// Pair a request with its confirmation from the same committed frame.
    pub fn adjustment_state(
        &self,
        control: &Adjustment,
        level: f64,
        readings: &[f64],
    ) -> (bool, Option<String>) {
        let gate = self.gate(
            level,
            control.requires,
            control.inhibits,
            control.feedback,
            readings,
        );
        let action = LEGEND.control_notices[gate.notice as usize];
        let id = ["", control.requires, control.inhibits][gate.blocker as usize];
        if id.is_empty() {
            return (
                gate.pressed > 0.,
                (!action.is_empty()).then(|| action.to_owned()),
            );
        }
        let label = self
            .controls
            .iter()
            .find(|c| c.id == id)
            .map_or(id, |c| c.label);
        (gate.pressed > 0., Some(format!("{action} {label}")))
    }
}

/// Evaluate the same elapsed-time sample for the simulation and the Earth renderer.
pub fn wind_sample([east, north]: [f64; 2], seconds: f64, gustiness: f64) -> [f64; 2] {
    use wind_sample as model;
    let mut p = model::DEFAULT_P;
    for (name, value) in [
        ("east", east),
        ("north", north),
        ("seconds", seconds),
        ("gustiness", gustiness),
    ] {
        p[model::p_slot(name).unwrap()] = value;
    }
    let mut y = [0.; model::Y_LEN];
    model::refresh_algebraics(0., &mut y, &p).expect("Timeline.WindSample bindings");
    ["windEast", "windNorth"].map(|name| y[model::y_slot(name).unwrap()])
}

/// Resolve partial edits against the site's wind at the time of the edit.
pub fn wind_settings([east, north]: [f64; 2], speed: Option<f64>, from: Option<f64>) -> [f64; 2] {
    use wind_setting as model;
    let mut p = model::DEFAULT_P;
    for (name, value) in [
        ("east", east),
        ("north", north),
        ("speed", speed.unwrap_or_default()),
        ("direction", from.unwrap_or_default()),
        ("changeSpeed", f64::from(speed.is_some())),
        ("changeDirection", f64::from(from.is_some())),
    ] {
        p[model::p_slot(name).unwrap()] = value;
    }
    let mut y = [0.; model::Y_LEN];
    model::refresh_algebraics(0., &mut y, &p).expect("Session.WindSetting bindings");
    ["windEast", "windNorth"].map(|name| y[model::y_slot(name).unwrap()])
}

fn project_heading(q: [f64; 4]) -> Option<[f64; 3]> {
    if !q.iter().all(|v| v.is_finite()) || q == [0.; 4] {
        return None;
    }
    let mut y = [0.; bearing::Y_LEN];
    bearing::refresh_algebraics(0., &mut y, &q).expect("Session.Bearing bindings");
    let read = |name| y[bearing::y_slot(name).unwrap()];
    (read("available") > 0.).then(|| ["heading", "degrees", "sector"].map(read))
}

#[cfg_attr(all(feature = "scene", target_arch = "wasm32"), wasm_bindgen(js_name = bodyBearing))]
pub fn body_bearing(x: f64, y: f64, z: f64, w: f64) -> Option<f64> {
    project_heading([x, y, z, w]).map(|[heading, ..]| heading)
}

#[cfg_attr(all(feature = "scene", target_arch = "wasm32"), wasm_bindgen(js_name = compassText))]
pub fn compass_text(x: f64, y: f64, z: f64, w: f64) -> String {
    let Some([_, degrees, sector]) = project_heading([x, y, z, w]) else {
        return "—".into();
    };
    let direction = LEGEND.directions[sector as usize];
    format!("{}  {:03}°  {direction}", LEGEND.heading, degrees as u16)
}

#[cfg_attr(all(feature = "scene", target_arch = "wasm32"), wasm_bindgen(js_name = positionText))]
pub fn position_text(east: f64, north: f64, up: f64) -> String {
    let value = |axis: usize, v: f64| {
        let name = LEGEND.coordinates[axis];
        if !v.is_finite() {
            return format!("{name} —");
        }
        format!("{name} {:.*} {}", LEGEND.precision, v, LEGEND.unit)
    };
    format!("{}   {}\n{}", value(0, east), value(1, north), value(2, up))
}

#[derive(Clone, Copy, Debug, Serialize)]
pub struct Page {
    pub bank: &'static str,
    pub section: &'static str,
    pub heading: &'static str,
    pub detail: &'static str,
}

#[derive(Serialize)]
pub struct Adjustment {
    pub id: &'static str,
    pub bank: &'static str,
    pub gesture: &'static str,
    pub min: f64,
    pub max: f64,
    pub neutral: f64,
    pub options: &'static [&'static str],
    pub unit: &'static str,
    pub positive_left: bool,
    pub endpoints: [&'static str; 2],
    pub requires: &'static str,
    pub inhibits: &'static str,
    pub feedback: Option<usize>,
}

impl Adjustment {
    pub fn ordered_endpoints(&self) -> [&'static str; 2] {
        if !matches!(self.gesture, "axis" | "lever") {
            return ["", ""];
        }
        let face = crate::actions::ControlFace::new(
            self.gesture == "axis",
            self.gesture == "lever",
            self.positive_left,
        );
        face.endpoints.map(|i| self.endpoints[i])
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Format {
    pub show_with: &'static str,
    pub summary: bool,
    pub timer: bool,
    pub states: &'static [&'static str],
}

#[derive(Serialize)]
pub struct Gauge {
    #[serde(skip)]
    format: Option<Format>,
    #[serde(skip)]
    hide_when_zero: bool,
    pub index: usize,
    pub bank: &'static str,
    pub label: &'static str,
    pub factor: f64,
    pub unit: &'static str,
    pub precision: usize,
}

impl Gauge {
    pub fn text(&self, value: f64) -> String {
        let n = reading(value, self.factor);
        if !n.is_finite() || (self.hide_when_zero && n.abs() < 1e-9) {
            return "—".into();
        }
        if let Some(format) = self.format {
            if !format.states.is_empty() {
                return if n >= 0. && n.fract() == 0. {
                    format.states.get(n as usize).copied().unwrap_or("—").into()
                } else {
                    "—".into()
                };
            }
            if format.timer {
                return duration_text(n, self.precision);
            }
        }
        let space = if self.unit.is_empty() || self.unit == "%" {
            ""
        } else {
            " "
        };
        format!("{:.*}{space}{}", self.precision, n, self.unit)
    }
}

fn duration_text(seconds: f64, precision: usize) -> String {
    let precision = precision.min(3);
    let scale = 10u64.pow(precision as u32);
    let ticks = (seconds.max(0.) * scale as f64).round() as u64;
    let mut text = format!("{}:{:02}", ticks / scale / 60, ticks / scale % 60);
    if precision > 0 {
        text.push_str(&format!(".{:0precision$}", ticks % scale));
    }
    text
}

#[derive(Serialize)]
pub struct Instruments {
    pub buttons: [&'static str; 14],
    #[serde(skip_serializing_if = "Option::is_none")]
    pub transmitter: Option<crate::gamepad::Transmitter>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub transmitter_shortcuts: Vec<crate::Shortcut>,
    pub symbols: Vec<crate::chart::Symbol>,
    pub chart_hint: &'static str,
    pub chart_gauge: Option<usize>,
    pub pages: &'static [Page],
    pub adjustments: Vec<Adjustment>,
    pub gauges: Vec<Gauge>,
}

impl Control {
    fn descriptor(&self, readouts: &[crate::Readout]) -> Adjustment {
        let (gesture, min, max) = match self.gesture {
            Gesture::Axis => ("axis", self.neutral - self.gain, self.neutral + self.gain),
            Gesture::Lever => ("lever", -self.limit, self.limit),
            Gesture::Ramp => ("lever", 0., self.limit),
            Gesture::Select => ("select", 0., self.options.len().saturating_sub(1) as f64),
            Gesture::Toggle => ("toggle", 0., 1.),
            Gesture::Count => ("count", 0., 1.),
            _ => ("button", 0., 1.),
        };
        Adjustment {
            id: self.id,
            bank: self.bank,
            gesture,
            min,
            max,
            neutral: self.neutral,
            options: self.options,
            unit: self.display_unit,
            positive_left: self.positive_left,
            endpoints: self.endpoints,
            requires: self.requires_input,
            inhibits: self.inhibited_by,
            feedback: readouts
                .iter()
                .position(|r| r.output_name == self.confirmed_by),
        }
    }
}

impl Panel {
    pub fn page(&self, bank: &str) -> Option<Page> {
        self.pages.iter().copied().find(|p| p.bank == bank)
    }

    pub fn has_page_in(&self, section: &str) -> bool {
        self.pages.iter().any(|page| {
            page.section == section
                && (self.controls.iter().any(|c| c.bank == page.bank)
                    || self.gauges().any(|g| g.bank == page.bank))
        })
    }

    pub fn instruments(&self) -> Instruments {
        let adjustments = self
            .controls
            .iter()
            .filter(|c| !c.bank.is_empty())
            .map(|c| c.descriptor(self.readouts))
            .collect();
        Instruments {
            buttons: self.button_bindings(),
            transmitter: self.transmitter(),
            transmitter_shortcuts: self
                .transmitter()
                .map_or_else(Vec::new, |t| self.shortcuts_with(Some(t))),
            pages: self.pages,
            adjustments,
            gauges: self.gauges().collect(),
            symbols: self.symbols(),
            chart_hint: self.chart_hint(),
            chart_gauge: self.chart_gauge(),
        }
    }

    pub(crate) fn gauges(&self) -> impl Iterator<Item = Gauge> + '_ {
        self.readouts
            .iter()
            .enumerate()
            .filter(|(_, r)| {
                !r.bank.is_empty()
                    && r.format.is_none_or(|f| {
                        f.show_with.is_empty() || self.controls.iter().any(|c| c.id == f.show_with)
                    })
            })
            .map(|(index, r)| Gauge {
                format: r.format,
                hide_when_zero: r.hide_when_zero,
                index,
                bank: r.bank,
                label: r.label,
                factor: r.factor,
                unit: r.display_unit,
                precision: r.precision,
            })
    }

    pub(crate) fn write_summary(&self, text: &mut String, values: &[f64]) {
        use std::fmt::Write;
        let mut separator = "\n";
        for gauge in self
            .gauges()
            .filter(|g| g.format.is_some_and(|f| f.summary))
        {
            let Some(&value) = values.get(gauge.index) else {
                continue;
            };
            if !value.is_finite() || (gauge.hide_when_zero && value.abs() < 1e-9) {
                continue;
            }
            let _ = write!(text, "{separator}{} {}", gauge.label, gauge.text(value));
            separator = "   ";
        }
    }

    /// Accept display units, as for keyboard trim and lever commands.
    pub fn set_level(&mut self, id: &str, value: f64) -> Result<(), String> {
        let Some(c) = self
            .controls
            .iter_mut()
            .find(|c| c.id == id && !c.bank.is_empty())
        else {
            return Err(format!("Unknown control {id}"));
        };
        let bounds = c.descriptor(self.readouts);
        if !value.is_finite() || !(bounds.min..=bounds.max).contains(&value) {
            return Err(format!("Outside the range of {id}"));
        }
        match c.gesture {
            Gesture::Toggle => return self.set_switch(id, value > 0.5),
            Gesture::Axis => c.override_axis = (value != c.neutral).then_some(value),
            Gesture::Lever | Gesture::Ramp => {
                c.value = value;
                return self.take_over(id);
            }
            Gesture::Select if value.fract() == 0. => c.value = value,
            _ => return Err(format!("Invalid adjustment for {id}")),
        }
        Ok(())
    }

    pub fn release_axes(&mut self) {
        for control in &mut self.controls {
            control.override_axis = None;
        }
    }

    pub fn display_values(&self) -> Vec<f64> {
        self.controls
            .iter()
            .filter(|c| !c.bank.is_empty())
            .map(|c| c.value)
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::Panel;
    use crate::Buttons;

    #[test]
    fn compass_wraps_at_north_and_uses_unrounded_octants() {
        for (bearing, expected) in [
            (0., "000°  N"),
            (359.7, "000°  N"),
            (22.45, "022°  N"),
            (67.49, "067°  NE"),
            (67.51, "068°  E"),
            (225., "225°  SW"),
        ] {
            let radians = (90.0_f64 - bearing).to_radians() / 2.;
            let label = super::compass_text(0., radians.sin(), 0., radians.cos());
            assert!(
                label.ends_with(expected),
                "{label} should end in {expected}"
            );
        }
        let half = std::f64::consts::FRAC_1_SQRT_2;
        assert_eq!(super::body_bearing(0., 0., half, half), None);
        assert_eq!(super::compass_text(0., 0., f64::NAN, 1.), "—");
        assert_eq!(
            super::position_text(23.1, f64::NAN, 6.),
            "East 23.1 m   North —\nUp 6.0 m"
        );
    }

    struct Tap(&'static str);
    impl Buttons for Tap {
        fn held(&self, _: &str) -> bool {
            false
        }
        fn tapped(&self, key: &str) -> bool {
            key == self.0
        }
    }

    #[test]
    fn walking_panel_accepts_fractional_axes_and_releases_held_commands() {
        for entity in ["UnitreeG1", "AgibotA3Ultra"] {
            let mut panel = Panel::for_entity(entity).unwrap();
            let controls = panel.instruments().adjustments;
            let slot = |id: &str| controls.iter().position(|c| c.id == id).unwrap();
            let stride = &controls[slot("stride")];
            let turn = &controls[slot("turn")];
            assert_eq!(stride.ordered_endpoints(), ["Back", "Forward"]);
            assert_eq!(turn.ordered_endpoints(), ["Left", "Right"]);
            assert_eq!(controls[slot("brisk")].gesture, "button");
            assert!(controls.iter().all(|c| c.bank == "Walking"));
            assert_eq!(
                controls.iter().any(|c| c.id == "crouch"),
                entity == "UnitreeG1"
            );
            assert!(panel.set_level("stride", 1.01).is_err());
            panel.set_level("stride", 0.25).unwrap();
            panel.set_level("turn", -0.5).unwrap();
            panel.update(&Tap("ShiftLeft"), 0.02);
            let levels = panel.display_values();
            for (id, value) in [("stride", 0.25), ("turn", -0.5), ("brisk", 1.)] {
                assert_eq!(levels[slot(id)], value);
                assert!(panel.inputs().contains(&(id.to_string(), value)));
            }
            panel.set_level("stride", stride.neutral).unwrap();
            panel.update(&Tap("KeyS"), 0.02);
            assert_eq!(panel.display_values()[slot("stride")], -1.);
            assert_eq!(panel.display_values()[slot("turn")], -0.5);
            panel.release_axes();
            panel.update(&Tap("NoKey"), 0.02);
            assert!(panel.display_values().iter().all(|value| *value == 0.));
        }
    }

    #[test]
    fn flight_shortcuts_leave_the_heading_switch_and_its_confirmation_independent() {
        use crate::deck::{Deck, Page, SHORTCUTS};
        let mut deck = Deck::default();
        let mut panel = Panel::for_entity("F16").unwrap();
        let shortcut = |shift| {
            SHORTCUTS
                .iter()
                .find(|&&(code, shifted, _)| code == "KeyI" && shifted == shift)
                .unwrap()
                .2
        };
        assert_eq!(deck.activate(shortcut(true)), None);
        assert!(deck.lamp && deck.screens[1].showing(Page::Map));
        assert_eq!(deck.activate(shortcut(false)), None);
        assert!(deck.lamp && deck.screens[1].showing(Page::Guidance));
        for &(code, _, _) in SHORTCUTS {
            assert!(!panel.keys().any(|key| key == code));
        }
        let heading = deck.activate(83).unwrap();
        assert_eq!(heading, "KeyJ");
        panel.update(&Tap(heading), 0.02);
        let controls = panel.instruments().adjustments;
        let slot = controls
            .iter()
            .position(|a| a.id == "headingHoldCommand")
            .unwrap();
        let level = panel.display_values()[slot];
        assert_eq!(level, 1.);
        let adjustment = &controls[slot];
        let mut readings = vec![0.; panel.readouts.len()];
        let feedback = adjustment.feedback.unwrap();
        assert_eq!(panel.readouts[feedback].output_name, "headingHoldActive");
        for (sample, status) in [(0., "Armed"), (1., "Active"), (f64::NAN, "—")] {
            readings[feedback] = sample;
            assert_eq!(
                panel.adjustment_state(adjustment, level, &readings),
                (true, Some(status.to_string()))
            );
        }
        panel.update(&Tap(heading), 0.02);
        assert_eq!(panel.display_values()[slot], 0.);
        assert!(deck.lamp);
    }

    #[test]
    fn flight_panel_and_input_sampler_share_the_engine_and_hold_interlocks() {
        let mut panel = Panel::for_entity("F16").unwrap();
        let controls = panel.instruments().adjustments;
        let field = |id| controls.iter().find(|a| a.id == id).unwrap();
        let value = |p: &Panel, id: &str| {
            p.inputs()
                .into_iter()
                .find(|(name, _)| name == id)
                .unwrap()
                .1
        };
        assert_eq!(controls.len(), panel.display_values().len());
        assert!(controls.iter().all(|a| panel.page(a.bank).is_some()));
        let throttle = field("throttle");
        assert_eq!(throttle.bank, "Flight");
        assert_eq!(
            panel.adjustment_state(throttle, 0., &[]).1.as_deref(),
            Some("Disable Engine cutoff")
        );
        panel.set_level(throttle.id, 0.75).unwrap();
        panel.update(&Tap("NoKey"), 0.);
        assert_eq!(value(&panel, "throttle"), 0.);
        panel.update(&Tap("KeyE"), 0.);
        assert_eq!(panel.adjustment_state(throttle, 0., &[]), (false, None));
        panel.set_level(throttle.id, 0.75).unwrap();
        panel.update(&Tap("KeyK"), 0.);
        assert_eq!(value(&panel, "throttle"), 0.75);
        assert_eq!(value(&panel, "autopilotCommand"), 1.);
        let hold = field("headingHoldCommand");
        assert_eq!(
            panel.adjustment_state(hold, 1., &[]).1.as_deref(),
            Some("Disable Heading and altitude hold")
        );
        panel.update(&Tap("KeyX"), 0.);
        assert_eq!(value(&panel, "autopilotCommand"), 0.);
        assert_eq!(
            panel.adjustment_state(hold, 1., &[]).1.as_deref(),
            Some("Enable Stability augmentation")
        );
    }

    #[test]
    fn powerboat_helm_and_light_place_port_on_the_left() {
        for entity in ["SeaRaySundancer320", "BostonWhaler190"] {
            let mut panel = Panel::for_entity(entity).unwrap();
            let controls = panel.instruments().adjustments;
            let shortcuts = panel.shortcuts();
            for (id, key, label) in [("helmLever", "KeyA", "A"), ("sweep", "KeyQ", "Q")] {
                let slot = controls.iter().position(|a| a.id == id).unwrap();
                assert_eq!(controls[slot].ordered_endpoints(), ["Port", "Starboard"]);
                let row = shortcuts.iter().find(|r| r.id == id).unwrap();
                assert_eq!(row.buttons[0].label, label);
                panel.update(&Tap(key), 0.02);
                assert_eq!(panel.display_values()[slot], 1.);
            }
        }
    }

    #[test]
    fn powerboat_trim_tabs_require_manual_control() {
        let mut panel = Panel::for_entity("SeaRaySundancer320").unwrap();
        let controls = panel.instruments().adjustments;
        let port = controls.iter().find(|a| a.id == "portTab").unwrap();
        assert_eq!(
            panel.adjustment_state(port, 1., &[]).1.as_deref(),
            Some("Disable Automatic trim")
        );
        panel.update(&Tap("Digit3"), 0.);
        assert_eq!(panel.adjustment_state(port, 0., &[]), (false, None));
    }
    #[test]
    fn course_gauges_follow_the_scenario_and_keep_clock_carries() {
        let mut panel = Panel::for_entity("Hobie16").unwrap();
        let course = panel.instruments().gauges;
        let read = |label| course.iter().find(|g| g.label == label).unwrap();
        assert_eq!(read("Course").text(3.), "2 · Port");
        assert_eq!(read("Course").text(1.5), "—");
        assert_eq!(read("Course").text(-1.), "—");
        assert_eq!(read("Course").text(6.), "—");
        assert_eq!(read("Best lap").text(0.), "—");
        assert_eq!(read("Lap").text(59.98), "1:00.0");
        assert_eq!(read("Race time").text(65.), "1:05");
        let mut values = vec![0.; panel.readouts.len()];
        values[read("To signal").index] = 61.;
        let summary = panel.status(&values, 0.);
        assert!(summary.contains("Course Pre-start"));
        assert!(summary.contains("To signal 1:01"));
        assert!(!summary.contains("Turns owed"));
        values[read("Course").index] = 2.;
        values[read("To signal").index] = 0.;
        values[read("Turns owed").index] = 1.;
        let summary = panel.status(&values, 62.);
        assert!(summary.contains("Course 1 · Port"));
        assert!(summary.contains("Turns owed 1"));
        assert!(!summary.contains("To signal"));
        let inputs = panel
            .controls
            .iter()
            .filter(|control| !control.optional)
            .map(|control| control.id.to_owned())
            .collect::<Vec<_>>();
        panel.connect(&inputs).unwrap();
        assert!(!panel.gauges().any(|g| g.bank == "Regatta"));
        assert!(!panel.status(&values, 62.).contains("Course"));
    }

    #[test]
    fn sail_trim_keeps_the_issued_controls_and_applied_readings_for_each_rig() {
        let mut cat = Panel::for_entity("Hobie16").unwrap();
        let mut sloop = Panel::for_entity("PilothouseSloop").unwrap();
        for id in ["outhaul", "downhaul", "halyard"] {
            cat.set_level(id, 0.8).unwrap();
            assert!(sloop.set_level(id, 0.8).is_err());
        }
        sloop.set_level("vang", 0.4).unwrap();
        assert!(cat.set_level("vang", 0.4).is_err());
        for label in ["Downhaul load", "Halyard load", "Clew offset", "Jib angle"] {
            assert!(cat.gauges().any(|g| g.label == label), "{label}");
        }
        assert!(sloop.gauges().any(|g| g.label == "Vang load"));
        for panel in [&mut cat, &mut sloop] {
            for mode in [1., 2., 0.] {
                panel.update(&Tap("Digit7"), 0.02);
                assert!(panel.inputs().contains(&("sailVortexLattice".into(), mode)));
            }
        }
    }

    #[test]
    fn touch_keyboard_and_reset_share_one_detent() {
        let mut panel = Panel::for_entity("Piccard").unwrap();
        let level = |p: &Panel| p.inputs().into_iter().find(|(k, _)| k == "mode").unwrap().1;
        assert!(panel.set_level("mode", 1.5).is_err());
        assert!(panel.set_level("mode", 4.).is_err());
        panel.set_level("mode", 2.).unwrap();
        panel.update(&Tap("KeyM"), 0.02);
        assert_eq!(level(&panel), 3.);
        panel.update(&Tap("KeyM"), 0.02);
        assert_eq!(level(&panel), 0.);
        panel.set_level("mode", 1.).unwrap();
        panel.reset();
        assert_eq!(level(&panel), 0.);
    }

    #[test]
    fn helm_release_and_signed_crew_lever_are_independent() {
        let mut panel = Panel::for_entity("Hobie16").unwrap();
        let update = |p: &mut Panel| {
            p.update(&Tap("-"), 0.02);
            p.inputs()
                .into_iter()
                .collect::<std::collections::BTreeMap<_, _>>()
        };
        assert!(panel.set_level("helm", f64::NAN).is_err());
        panel.set_level("helm", 0.5).unwrap();
        panel.set_level("foreAft", -0.45).unwrap();
        assert_eq!(update(&mut panel)["helm"], 0.5);
        panel.release_axes();
        let values = update(&mut panel);
        assert_eq!(values["helm"], 0.);
        assert_eq!(values["foreAft"], -0.45);
        assert!(!panel.instruments().gauges.is_empty());
        assert_eq!(
            panel.display_values().len(),
            panel.instruments().adjustments.len()
        );
    }
}
