//! Analog device samples in the W3C standard order. Axis signs are right and down.
use crate::actions::LEGEND;
#[cfg(all(feature = "scene", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod stick {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/stick.rs"
    ));
}
#[allow(dead_code, non_snake_case, unused_variables)]
mod controller {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated/controller.rs"
    ));
}

/// Display names used by the control legend on both hosts.
pub use crate::actions::pad_label as label;

#[derive(Clone, Copy, serde::Serialize)]
pub struct Transmitter {
    pub selector: &'static str,
    pub detent: usize,
    pub axes: [&'static str; 4],
    pub positive: [&'static str; 4],
    pub negative: [&'static str; 4],
    pub labels: [&'static str; 2],
}

impl crate::Panel {
    /// Session shortcuts yield only to commands present on this connected entity.
    pub fn button_bindings(&self) -> [&'static str; 14] {
        let mut bindings = LEGEND.buttons;
        for (button, code) in bindings.iter_mut().zip(LEGEND.overrides) {
            if !code.is_empty() && self.controls.iter().any(|c| c.alternate.0 == code) {
                *button = code;
            }
        }
        bindings
    }

    pub fn transmitter(&self) -> Option<Transmitter> {
        self.transmitter.filter(|t| {
            self.controls
                .iter()
                .any(|c| c.id == t.selector && c.options.len() > t.detent)
        })
    }

    pub fn active_transmitter(&self) -> Option<Transmitter> {
        self.transmitter().filter(|t| {
            self.controls
                .iter()
                .any(|c| c.id == t.selector && c.value == t.detent as f64)
        })
    }
}

#[derive(Debug, Clone, Default)]
pub struct Sticks {
    raw: [f32; 4],
    axes: [f64; 4],
}

fn response(axis: usize, raw: f32, prior: f64, dt: f64, transmitter: bool) -> [f64; 2] {
    let mut y = [0.; stick::Y_LEN];
    let value = if raw.is_finite() { f64::from(raw) } else { 0. };
    let p = [(axis + 1) as f64, value, prior, dt, f64::from(transmitter)];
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
        self.advance(dt, false);
    }

    /// The transmitter layout changes the keyboard in one detent. Physical
    /// sticks remain the same four channels across all selector detents.
    pub fn sample_for(&mut self, panel: &crate::Panel, dt: f64) {
        self.advance(dt, panel.transmitter().is_some());
    }

    fn advance(&mut self, dt: f64, transmitter: bool) {
        for (i, axis) in self.axes.iter_mut().enumerate() {
            *axis = response(i, self.raw[i], *axis, dt, transmitter)[1];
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
                .any(|(i, &x)| response(i, x, 0., 0., false)[0] != 0.);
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
    fn rdd2_switches_to_two_sticks_without_losing_live_roll_or_pitch() {
        struct Pilot<'a>(&'a [&'a str], Sticks);
        impl crate::Buttons for Pilot<'_> {
            fn tapped(&self, key: &str) -> bool {
                self.0.contains(&key)
            }
            fn held(&self, _: &str) -> bool {
                false
            }
            fn pressure(&self, code: &str) -> f64 {
                self.1.pressure(code)
            }
        }
        let mut panel = crate::Panel::for_entity("Rdd2").unwrap();
        let mut sample = |codes: &[&str], axes: [f32; 4]| {
            let mut sticks = Sticks::default();
            sticks.set(&axes);
            sticks.sample_for(&panel, 0.04);
            panel.update(&Pilot(codes, sticks), 0.04);
            let inputs = panel.inputs();
            ["arm", "flightMode", "climb", "yaw", "right", "forward"]
                .map(|id| inputs.iter().find(|(name, _)| name == id).unwrap().1)
        };
        assert_eq!(
            sample(&["PadStart", "KeyW"], [0.; 4]),
            [1., 0., 0., 0., 0., 0.5]
        );
        assert_eq!(
            sample(&["PadDown"], [-1., -1., 1., -1.]),
            [1., 2., 1., 1., 1., 1.]
        );
        assert_eq!(
            sample(&["KeyW", "KeyA", "ArrowRight", "ArrowUp"], [0.; 4]),
            [1., 2., 0.5, 0.5, 0.5, 0.5]
        );
        assert_eq!(sample(&["KeyR", "KeyE"], [0.; 4]), [1., 2., 0., 0., 0., 0.]);
        assert_eq!(
            sample(&["PadUp", "KeyR", "KeyQ"], [0.; 4]),
            [1., 0., 0.5, 0., -0.5, 0.]
        );
        assert_eq!(
            sample(&["PadUp", "KeyF", "KeyS"], [0.; 4]),
            [1., 1., -0.5, 0., 0., -0.5]
        );
        assert_eq!(sample(&["PadStart"], [1.; 4]), [0., 1., 0., 0., 0., 0.]);
    }

    #[test]
    fn stick_face_projects_commands_and_the_applied_thumb_position() {
        let sample = |left| {
            crate::actions::transmitter_stick([110., 20.], [10., 20., 100., 100.], left, [1., -1.])
        };
        let [x, y, u, v] = sample(true);
        assert_eq!(x, -y);
        assert!((x.hypot(y) - 1.).abs() < 1e-12);
        assert_eq!([u, v], [10., 90.]);
        assert_eq!(sample(false), [-x, y, 90., 90.]);
    }

    #[test]
    fn transmitter_tracks_reversal_and_release_on_the_first_active_sample() {
        let panel = crate::Panel::for_entity("Rdd2").unwrap();
        let mut sticks = Sticks::default();
        for dt in [0.0025, 0.01, 0.04] {
            sticks.set(&[1.; 4]);
            sticks.sample_for(&panel, dt);
            assert_eq!(sticks.axes, [1.; 4]);
            sticks.set(&[-1.; 4]);
            sticks.sample_for(&panel, 0.);
            assert_eq!(sticks.axes, [1.; 4]);
            sticks.sample_for(&panel, dt);
            assert_eq!(sticks.axes, [-1.; 4]);
            sticks.set(&[0.09, -0.11, 0.05, -0.05]);
            sticks.sample_for(&panel, dt);
            assert_eq!(sticks.axes, [0.; 4]);
        }
    }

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
