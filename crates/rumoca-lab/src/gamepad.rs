//! Analog device samples in the W3C standard order. Axis signs are right and down.
use crate::actions::LEGEND;
#[cfg(all(feature = "scene", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod stick {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/actions/generated/stick.rs"));
}
#[allow(dead_code, non_snake_case, unused_variables)]
mod controller {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/actions/generated/controller.rs"));
}

/// Display names used by the control legend on both hosts.
pub use crate::actions::pad_label as label;

#[derive(Debug, Clone, Default)]
pub struct Sticks {
    raw: [f32; 4],
    axes: [f64; 4],
}

fn response(axis: usize, raw: f32, prior: f64, dt: f64) -> [f64; 2] {
    let mut y = [0.; stick::Y_LEN];
    let value = if raw.is_finite() { f64::from(raw) } else { 0. };
    let p = [(axis + 1) as f64, value, prior, dt];
    stick::refresh_algebraics(0., &mut y, &p).expect("Session.Stick bindings");
    ["demand", "pressure"].map(|name| y[stick::y_slot(name).unwrap()])
}

impl Sticks {
    pub fn set(&mut self, axes: &[f32]) {
        let Ok(raw) = axes.try_into() else {
            self.clear();
            return;
        };
        self.raw = raw;
    }

    pub fn clear(&mut self) {
        *self = Self::default();
    }

    pub fn sample(&mut self, dt: f64) {
        for (i, axis) in self.axes.iter_mut().enumerate() {
            *axis = response(i, self.raw[i], *axis, dt)[1];
        }
    }
    pub fn pressure(&self, code: &str) -> f64 {
        let [x, y, roll, pitch] = self.axes;
        match code {
            "PadLeftUp" => -y,
            "PadLeftDown" => y,
            "PadLeftLeft" => -x,
            "PadLeftRight" => x,
            "PadRightLeft" => -roll,
            "PadRightRight" => roll,
            "PadRightUp" => -pitch,
            "PadRightDown" => pitch,
            _ => 0.,
        }
        .max(0.)
    }
}

/// The capture latch survives removal of a dialog, focus changes and device loss.
/// A held actuator cannot become a new press on the next input sample.
#[derive(Default)]
#[cfg_attr(all(feature = "scene", target_arch = "wasm32"), wasm_bindgen)]
pub struct SessionController {
    blocked: bool,
    yaw: f64,
    elevation: f64,
    cycle: bool,
}

#[cfg_attr(all(feature = "scene", target_arch = "wasm32"), wasm_bindgen)]
impl SessionController {
    #[cfg_attr(
        all(feature = "scene", target_arch = "wasm32"),
        wasm_bindgen(constructor)
    )]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn release(&mut self) {
        *self = Self {
            blocked: true,
            ..Self::default()
        };
    }

    pub fn sample(
        &mut self,
        axes: &[f32],
        buttons: &[u8],
        left: f64,
        right: f64,
        dt: f64,
        captured: bool,
    ) -> bool {
        if axes.len() != 4
            || buttons.len() != LEGEND.buttons.len()
            || !left.is_finite()
            || !right.is_finite()
            || !dt.is_finite()
        {
            self.release();
            return false;
        }
        let deflected = self.blocked
            && axes
                .iter()
                .enumerate()
                .any(|(i, &x)| response(i, x, 0., 0.)[0] != 0.);
        let trim = LEGEND
            .buttons
            .iter()
            .zip(buttons)
            .any(|(&code, &v)| code == "PadDown" && v != 0);
        let p = [
            f64::from(captured),
            f64::from(self.blocked),
            f64::from(buttons.iter().any(|&v| v != 0)),
            f64::from(deflected),
            f64::from(trim),
            left.clamp(0., 1.),
            right.clamp(0., 1.),
            self.yaw,
            self.elevation,
            dt,
        ];
        let mut y = [0.; controller::Y_LEN];
        controller::refresh_algebraics(0., &mut y, &p).expect("Session.Controller bindings");
        let read = |name| y[controller::y_slot(name).unwrap()];
        self.blocked = read("waiting") > 0.;
        self.cycle = read("canCycle") > 0.;
        self.yaw = read("yaw");
        self.elevation = read("elevation");
        !self.blocked
    }

    pub fn yaw(&self) -> f64 {
        self.yaw
    }
    pub fn elevation(&self) -> f64 {
        self.elevation
    }
    pub fn can_cycle(&self) -> bool {
        self.cycle
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn captured_actuators_rearm_only_after_neutral() {
        let mut pad = SessionController::new();
        let mut buttons = [0; 14];
        let axes = [0.1, 0., 0., 0.];
        buttons[0] = 1;
        assert!(pad.sample(&axes, &buttons, 1., 0., 0.05, false));
        assert!(pad.yaw() > 0.);
        assert!(!pad.sample(&axes, &buttons, 1., 0., 0.05, true));
        assert_eq!(pad.yaw(), 0.);
        assert!(!pad.sample(&axes, &buttons, 0., 0., 0.05, false));
        buttons[0] = 0;
        assert!(!pad.sample(&[0., 0., 0.11, 0.], &buttons, 0., 0., 0.05, false));
        assert!(!pad.sample(&axes, &buttons, 0., 0.1, 0.05, false));
        assert!(pad.sample(&axes, &buttons, 0., 0., 0.05, false));
        assert!(pad.can_cycle());
        buttons[11] = 1;
        assert!(pad.sample(&axes, &buttons, 0., 0., 0.05, false));
        assert!(!pad.can_cycle());
        pad.release();
        assert!(!pad.sample(&axes, &buttons, 0., 0., 0.05, false));
    }

    #[test]
    fn triggers_no_commands_at_rest_or_after_disconnect() {
        let mut pad = Sticks::default();
        pad.set(&[0.09, 0.11, -0.04, f32::NAN]);
        pad.sample(0.5);
        assert_eq!(pad.axes, [0.; 4]);
        pad.set(&[-1., -1., 0.5, 1.]);
        pad.sample(1.);
        assert_eq!(pad.pressure("PadLeftUp"), 1.);
        assert_eq!(pad.pressure("PadLeftLeft"), 1.);
        assert_eq!(pad.pressure("PadRightDown"), 1.);
        assert_eq!(pad.pressure("PadRightUp"), 0.);
        assert!((0.1..0.35).contains(&pad.pressure("PadRightRight")));
        pad.set(&[]);
        assert_eq!(pad.axes, [0.; 4]);
    }
    #[test]
    fn response_is_independent_of_frame_rate() {
        let sample = |n| {
            let mut pad = Sticks::default();
            pad.set(&[0., 0., -0.7, 0.]);
            for _ in 0..n {
                pad.sample(0.1 / f64::from(n));
            }
            pad.pressure("PadRightLeft")
        };
        assert!((sample(2) - sample(12)).abs() < 1e-12);
    }
}
