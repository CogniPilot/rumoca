//! A tachometer reads shaft phase before it is wrapped into a pose quaternion.
use crate::Panel;
use std::f64::consts::TAU;
use std::fmt::Write;

#[derive(Clone, Copy)]
pub(crate) struct Rotation {
    pub link: u32,
    pub repeats: u32,
}

struct Shaft {
    phase: f64,
    rpm: f64,
    swept: bool,
    link: u32,
    label: &'static str,
}

impl Shaft {
    fn update(&mut self, phase: f64, dt: f64, repeats: u32) {
        let delta = phase - self.phase;
        self.phase = phase;
        self.rpm = delta * 60. / (TAU * dt);
        // Resolve at least two samples per repeated feature. Hysteresis
        // keeps a small change in frame time from flickering the blades.
        let limit = if self.swept { 0.36 } else { 0.5 };
        self.swept = delta.abs() * f64::from(repeats) > TAU * limit;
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
            let sense = if s.rpm.abs() < 0.5 {
                ""
            } else if s.rpm > 0. {
                " CCW"
            } else {
                " CW"
            };
            let _ = write!(result, "{} {:.0} RPM{sense}", s.label, s.rpm.abs());
        }
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
