//! A tachometer reads shaft phase before it is wrapped into a pose quaternion.
use crate::{Panel, deck::instruments::ShaftExposure};
use std::fmt::Write;

impl Panel {
    pub fn has_tachometers(&self) -> bool {
        self.readouts.iter().any(|r| r.rotation.is_some())
    }

    /// Use the connected selector's labels and current value, including keyboard changes.
    pub fn instrument_detail(&self) -> String {
        let mut text = String::new();
        for control in self.controls.iter().filter(|c| c.show_in_telemetry) {
            let Some(option) = control.options.get(control.value as usize) else {
                continue;
            };
            if !text.is_empty() {
                text.push('\n');
            }
            let _ = write!(text, "{}   {option}", control.label);
        }
        text
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Rotation {
    pub link: u32,
    pub repeats: u32,
}

struct Shaft {
    phase: f64,
    rpm: f64,
    sense: i8,
    swept: bool,
    link: u32,
    label: &'static str,
}

impl Shaft {
    fn update(&mut self, phase: f64, dt: f64, repeats: u32) {
        let sample = ShaftExposure::Input {
            previous: self.phase,
            phase,
            elapsed: dt,
            repeats: repeats.into(),
            wasSwept: self.swept.into(),
        }
        .project();
        self.phase = phase;
        self.rpm = sample.rpm;
        self.sense = sample.sense as i8;
        self.swept = sample.swept > 0.;
    }
}

/// Motion detail shared by the viewport and its instruments.
#[derive(Default)]
pub struct Tachometers {
    last: Option<f64>,
    shafts: Vec<Shaft>,
}

impl Tachometers {
    pub fn sample(&mut self, panel: &Panel, readouts: &[f64], time: f64) {
        let dt = time - self.last.replace(time).unwrap_or(time);
        if dt <= 0. {
            self.shafts.clear();
        }
        let phases = panel
            .readouts
            .iter()
            .zip(readouts)
            .filter_map(|(r, &x)| r.rotation.map(|shaft| (shaft, r.label, x)));
        for (i, (rotation, label, phase)) in phases.enumerate() {
            if let Some(shaft) = self.shafts.get_mut(i) {
                shaft.update(phase, dt, rotation.repeats);
            } else {
                self.shafts.push(Shaft {
                    phase,
                    rpm: 0.,
                    sense: 0,
                    swept: false,
                    link: rotation.link - 1,
                    label,
                });
            }
        }
    }

    pub fn swept(&self, slot: usize) -> bool {
        self.shafts
            .iter()
            .any(|s| s.swept && s.link as usize == slot)
    }

    pub fn slots(&self) -> Vec<u32> {
        self.shafts
            .iter()
            .filter(|s| s.swept)
            .map(|s| s.link)
            .collect()
    }

    pub fn detail(&self) -> String {
        let mut result = String::new();
        for s in &self.shafts {
            if !result.is_empty() {
                result.push('\n');
            }
            let sense = match s.sense {
                1 => " CCW",
                -1 => " CW",
                _ => "",
            };
            let _ = write!(result, "{} {:.0} RPM{sense}", s.label, s.rpm.abs());
        }
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::f64::consts::TAU;

    fn frame(panel: &Panel, phase: f64) -> Vec<f64> {
        panel
            .readouts
            .iter()
            .map(|r| match r.rotation {
                Some(shaft) if shaft.link == 1 || shaft.link == 3 => phase,
                Some(_) => -phase,
                None => 0.,
            })
            .collect()
    }

    #[test]
    fn selector_telemetry_tracks_the_connected_flight_mode_without_motor_speeds() {
        let mut panel = Panel::for_entity("Rdd2").unwrap();
        assert!(panel.has_tachometers());
        assert_eq!(panel.instrument_detail(), "Flight mode   Position hold");
        panel.set_level("flightMode", 1.).unwrap();
        assert_eq!(panel.instrument_detail(), "Flight mode   Auto level");
        panel.set_level("flightMode", 2.).unwrap();
        assert_eq!(panel.instrument_detail(), "Flight mode   Acro");
        panel.reset();
        assert_eq!(panel.instrument_detail(), "Flight mode   Position hold");
        let inputs = panel
            .controls
            .iter()
            .filter(|c| c.id != "flightMode")
            .map(|c| c.id.to_owned())
            .collect::<Vec<_>>();
        panel.connect(&inputs).unwrap();
        assert!(panel.instrument_detail().is_empty());
        assert!(!Panel::default().has_tachometers());
    }

    #[test]
    fn exposure_hysteresis_is_per_repeated_feature_and_uses_signed_rpm() {
        let mut shaft = Shaft {
            phase: 0.,
            rpm: 0.,
            sense: 0,
            swept: false,
            link: 0,
            label: "Pinwheel",
        };
        let mut phase = 0.;
        for (turns, swept) in [(0.21, false), (0.27, true), (0.21, true), (-0.17, false)] {
            phase += turns * TAU;
            shaft.update(phase, 1., 2);
            assert_eq!(shaft.swept, swept);
            assert!((shaft.rpm - turns * 60.).abs() < 1e-10);
        }
        assert_eq!(shaft.sense, -1);
        shaft.update(phase, 1., 2);
        assert_eq!(shaft.sense, 0);
    }

    #[test]
    fn counts_complete_revolutions_and_restores_sharp_blades_in_slow_motion() {
        let panel = Panel::for_entity("Rdd2").unwrap();
        let mut meter = Tachometers::default();
        meter.sample(&panel, &frame(&panel, 0.), 0.);
        assert!(meter.slots().is_empty());
        meter.sample(&panel, &frame(&panel, TAU * 2.), 1. / 60.);
        assert_eq!(meter.slots(), [0, 1, 2, 3]);
        assert_eq!(
            meter.detail(),
            "Front right 7200 RPM CCW\nRear right 7200 RPM CW\nRear left 7200 RPM CCW\nFront left 7200 RPM CW"
        );
        meter.sample(&panel, &frame(&panel, TAU * 2.02), 1.01 / 60.);
        assert!(meter.slots().is_empty());
        assert!(meter.detail().contains("7200 RPM"));
        meter.sample(&panel, &frame(&panel, 0.), 0.);
        assert!(meter.detail().lines().all(|s| s.ends_with("0 RPM")));
        assert!(meter.slots().is_empty());
    }
}
