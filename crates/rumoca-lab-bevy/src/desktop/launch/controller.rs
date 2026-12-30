//! Native input samples in the same order as the browser's standard gamepad.
use super::{Action, Catalog, Picker, Screen, pad::Pad};
use bevy::prelude::*;
use gilrs::{Axis, Button, Gamepad, Gilrs};
use rumoca_lab::actions::{Id, LEGEND};
use rumoca_lab::gamepad::{SessionController, Sticks};
use std::collections::BTreeSet;

const BUTTONS: [Button; 14] = [
    Button::South,
    Button::East,
    Button::West,
    Button::North,
    Button::LeftTrigger,
    Button::RightTrigger,
    Button::Select,
    Button::Start,
    Button::LeftThumb,
    Button::RightThumb,
    Button::DPadUp,
    Button::DPadDown,
    Button::DPadLeft,
    Button::DPadRight,
];

pub(super) struct Device(Option<Gilrs>);
impl Default for Device {
    fn default() -> Self {
        Self(
            Gilrs::new()
                .map_err(|err| warn!("Gamepad unavailable: {err}"))
                .ok(),
        )
    }
}

#[derive(Default)]
pub(super) struct Sample {
    pub sticks: Sticks,
    pub buttons: BTreeSet<&'static str>,
    pub taps: BTreeSet<&'static str>,
    pub look: Vec2,
    routing: SessionController,
    bindings: Option<[&'static str; 14]>,
    previous: [bool; 14],
}

impl Sample {
    fn clear(&mut self) {
        self.sticks.clear();
        self.buttons.clear();
        self.taps.clear();
        self.look = Vec2::ZERO;
    }

    fn update(&mut self, pad: &Gamepad<'_>, dt: f32, captured: bool) -> [bool; 4] {
        let axes = [
            pad.value(Axis::LeftStickX),
            -pad.value(Axis::LeftStickY),
            pad.value(Axis::RightStickX),
            -pad.value(Axis::RightStickY),
        ];
        let level = |button| pad.button_data(button).map_or(0., |b| f64::from(b.value()));
        let triggers = [level(Button::LeftTrigger2), level(Button::RightTrigger2)];
        self.dispatch(
            axes,
            BUTTONS.map(|b| pad.is_pressed(b)),
            triggers,
            dt,
            captured,
        )
    }

    fn dispatch(
        &mut self,
        axes: [f32; 4],
        down: [bool; 14],
        triggers: [f64; 2],
        dt: f32,
        captured: bool,
    ) -> [bool; 4] {
        let last = std::mem::replace(&mut self.previous, down);
        let [left, right] = triggers;
        let active =
            self.routing
                .sample(&axes, &down.map(u8::from), left, right, dt.into(), captured);
        let mut actions = [false; 4];
        if active {
            self.buttons.clear();
            self.taps.clear();
            self.sticks.set(&axes);
            self.look = Vec2::new(self.routing.yaw() as f32, self.routing.elevation() as f32);
        } else {
            self.clear();
        }
        let bindings = self.bindings.unwrap_or(LEGEND.buttons);
        let can_cycle = self.routing.can_cycle()
            && !bindings
                .iter()
                .zip(down)
                .any(|(code, pressed)| pressed && LEGEND.vertical.contains(code));
        for (i, code) in bindings.into_iter().enumerate().filter(|(i, _)| down[*i]) {
            let pressed = !last[i];
            match code {
                "menu" if captured || active => actions[0] |= pressed,
                "PadB" if captured => actions[0] |= pressed,
                _ if !active => (),
                "pause" => actions[1] = pressed,
                "previousCamera" => actions[2] = pressed && can_cycle,
                "cycleCamera" => actions[3] = pressed && can_cycle,
                _ => {
                    self.buttons.insert(code);
                    if pressed {
                        self.taps.insert(code);
                    }
                }
            }
        }
        actions
    }

    pub fn orientation(&self) -> Quat {
        Quat::from_euler(EulerRot::YXZ, self.look.x, self.look.y, 0.)
    }
}

pub(super) fn poll(
    mut device: NonSendMut<Device>,
    mut picker: ResMut<Picker>,
    mut input: ResMut<Pad>,
    catalog: Res<Catalog>,
    runtime: Res<super::live::Runtime>,
    window: Query<&Window, With<bevy::window::PrimaryWindow>>,
    time: Res<Time>,
) {
    let Some(device) = device.0.as_mut() else {
        return;
    };
    while device.next_event().is_some() {}
    let controller = device.gamepads().next().map(|(_, pad)| pad);
    if picker.controller != controller.is_some() {
        picker.controller = controller.is_some();
    }
    let Some(pad) = controller
        .filter(|_| window.single().is_ok_and(|w| w.focused) && picker.screen == Screen::Running)
    else {
        input.controller.clear();
        input.controller.routing.release();
        return;
    };
    let captured = picker.overlay.section.is_some() && !picker.overlay.hidden;
    input.controller.bindings = runtime.controls().map(rumoca_lab::Panel::button_bindings);
    let [menu, pause, previous, next] = input.controller.update(&pad, time.delta_secs(), captured);
    if menu {
        picker.apply(
            Action::Hud(if captured { Id::Close } else { Id::Menu }),
            &catalog,
        );
    }
    if pause {
        picker.apply(Action::Hud(Id::Pause), &catalog);
    }
    if previous != next {
        picker.cycle_camera(&catalog, if next { 1. } else { -1. });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn connected_transmitter_claims_start_and_both_dpad_detents() {
        let panel = rumoca_lab::Panel::for_entity("Rdd2").unwrap();
        let mut sample = Sample {
            bindings: Some(panel.button_bindings()),
            ..Default::default()
        };
        for (button, code) in [
            (Button::Start, "PadStart"),
            (Button::DPadUp, "PadUp"),
            (Button::DPadDown, "PadDown"),
        ] {
            let pressed =
                BUTTONS.map(|b| b == button || b == Button::DPadLeft && button != Button::Start);
            let actions = sample.dispatch([0.; 4], pressed, [0.; 2], 0.04, false);
            assert_eq!(actions, [false; 4]);
            assert!(sample.taps.contains(code));
            sample.dispatch([0.; 4], pressed, [0.; 2], 0.04, false);
            assert!(sample.taps.is_empty());
            sample.dispatch([0.; 4], [false; 14], [0.; 2], 0.04, false);
        }
        sample.bindings = None;
        let start = BUTTONS.map(|b| b == Button::Start);
        assert_eq!(
            sample.dispatch([0.; 4], start, [0.; 2], 0.04, false),
            [false, true, false, false]
        );
    }

    #[test]
    fn neutral_sticks_and_common_trigger_response() {
        let mut sample = Sample::default();
        for _ in 0..16 {
            sample.dispatch([0.; 4], [false; 14], [0.52, 0.52], 0.05, false);
        }
        assert!((sample.look.y - std::f32::consts::FRAC_PI_4).abs() < 0.001);
        assert_eq!(sample.look.x, 0.);
        let mut buttons = [false; 14];
        buttons[0] = true;
        sample.dispatch([-1.; 4], buttons, [0.; 2], 0.05, false);
        assert!(sample.taps.contains("PadA"));
        assert_eq!(sample.sticks.pressure("PadLeftUp"), 0.);
        sample.sticks.sample(0.05);
        assert!(sample.sticks.pressure("PadLeftUp") > 0.);
        for captured in [true, false] {
            sample.dispatch([-1.; 4], buttons, [0.; 2], 0.05, captured);
            assert!(sample.buttons.is_empty() && sample.taps.is_empty());
            assert_eq!(sample.sticks.pressure("PadLeftUp"), 0.);
            assert_eq!(sample.look, Vec2::ZERO);
        }
        sample.dispatch([0.; 4], [false; 14], [0.; 2], 0.05, false);
        sample.dispatch([0.; 4], buttons, [0.; 2], 0.05, false);
        assert!(sample.taps.contains("PadA"));
    }
}
