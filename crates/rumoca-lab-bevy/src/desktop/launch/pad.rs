//! A pointer holds one GUI chord until it is released, even outside its button.
use super::{
    Action, Picker, Screen,
    controls::Keyboard,
    ui::{EDGE, FIELD, MUTED, TEXT, Tint, button, label, row},
};
use bevy::{
    picking::{
        hover::Hovered,
        pointer::{PointerId, PointerPressState},
    },
    prelude::*,
};
use rumoca_lab::{Buttons, Chord};
use std::collections::BTreeSet;

#[derive(Default, Resource)]
pub(super) struct Pad {
    pub controller: super::controller::Sample,
    pub sticks: [Option<super::transmitter::Capture>; 2],
    capture: bool,
    cockpit: Option<&'static str>,
    over_widget: bool,
    fingers: Vec<(PointerId, Vec<String>)>,
    taps: BTreeSet<String>,
}

impl Pad {
    fn press(&mut self, id: PointerId, chord: &[String]) {
        self.fingers.retain(|(finger, _)| *finger != id);
        for key in chord {
            if !self.held(key) {
                self.taps.insert(key.clone());
            }
        }
        self.fingers.push((id, chord.to_vec()));
    }

    pub(super) fn cockpit_button(&mut self, key: Option<&'static str>, captured: bool) {
        self.capture |= captured;
        if let Some(code) = key
            && self.cockpit != key
        {
            self.taps.insert(code.to_owned());
        }
        self.cockpit = key;
    }

    pub(super) fn over_widget(&self) -> bool {
        self.over_widget
    }

    fn held(&self, key: &str) -> bool {
        self.cockpit == Some(key)
            || self
                .fingers
                .iter()
                .any(|(_, buttons)| buttons.iter().any(|k| k == key))
    }

    pub fn active(&self) -> bool {
        self.capture || !self.fingers.is_empty() || self.sticks.iter().any(Option::is_some)
    }

    pub fn zoom(&self, delta: f32) -> f32 {
        if self.over_widget { 0. } else { delta }
    }
}

pub(super) struct Inputs<'a>(pub Keyboard<'a>, pub &'a mut Pad);

impl Inputs<'_> {
    /// Vehicle stick pressure and panel controls share the simulation clock.
    /// Camera triggers and menu buttons continue to use the device poll clock.
    pub(super) fn advance(&mut self, panel: &rumoca_lab::Panel, elapsed: f64, speed: f64) -> f64 {
        let dt = elapsed * speed;
        if dt > 0. {
            self.1.controller.sticks.sample_for(panel, dt);
        }
        dt
    }
}

impl Buttons for Inputs<'_> {
    fn held(&self, code: &str) -> bool {
        self.0.held(code) || self.1.held(code) || self.1.controller.buttons.contains(code)
    }

    fn tapped(&self, code: &str) -> bool {
        self.0.tapped(code) || self.1.taps.contains(code) || self.1.controller.taps.contains(code)
    }

    fn pressure(&self, code: &str) -> f64 {
        self.1.controller.sticks.pressure(code)
    }
}

pub(super) fn release(
    picker: Res<Picker>,
    hovered: Query<&Hovered>,
    mouse: Res<ButtonInput<MouseButton>>,
    pointers: Query<(&PointerId, &PointerPressState)>,
    windows: Query<&Window>,
    mut pad: ResMut<Pad>,
) {
    pad.over_widget = hovered.iter().any(|h| h.0);
    if mouse.just_pressed(MouseButton::Left) {
        pad.capture = pad.over_widget;
    } else if !mouse.pressed(MouseButton::Left) {
        pad.capture = false;
    }
    if picker.screen != Screen::Running
        || !matches!(
            picker.overlay.section,
            Some(rumoca_lab::actions::Id::Controls | rumoca_lab::actions::Id::Players)
        )
        || picker.paused
        || !windows.iter().any(|w| w.focused)
    {
        pad.fingers.clear();
        pad.taps.clear();
    } else {
        pad.fingers.retain(|(finger, _)| {
            pointers
                .iter()
                .any(|(id, state)| id == finger && state.is_primary_pressed())
        });
    }
}

pub(super) fn finish(mut pad: ResMut<Pad>) {
    pad.taps.clear();
}

pub(super) fn key_button(parent: &mut ChildSpawnerCommands, chord: &Chord, controller: bool) {
    let keys = chord.keys.clone();
    parent
        .spawn((
            Hovered::default(),
            Tint(FIELD),
            Node {
                height: px(40),
                min_width: px(56),
                padding: UiRect::horizontal(px(10)),
                justify_content: JustifyContent::Center,
                align_items: AlignItems::Center,
                border: UiRect::all(px(1)),
                border_radius: BorderRadius::all(px(7)),
                ..default()
            },
            BackgroundColor(FIELD),
            BorderColor::all(EDGE),
        ))
        .observe(move |ev: On<PointerPress>, mut pad: ResMut<Pad>| {
            if ev.button == PointerButton::Primary {
                pad.press(ev.pointer.id, &keys);
            }
        })
        .with_child(label(
            if controller && !chord.pad.is_empty() {
                format!("{} · {}", chord.label, chord.pad)
            } else {
                chord.label.clone()
            },
            14.,
            TEXT,
        ));
}

pub(super) fn pagination(body: &mut ChildSpawnerCommands, page: usize, pages: usize) {
    if pages > 1 {
        body.spawn(row()).with_children(|r| {
            button(
                r,
                "Previous",
                Action::ControlPage((page + pages - 1) % pages),
                FIELD,
                TEXT,
                36.,
            );
            r.spawn(label(format!("{} / {pages}", page + 1), 14., MUTED));
            button(
                r,
                "Next",
                Action::ControlPage((page + 1) % pages),
                FIELD,
                TEXT,
                36.,
            );
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn overlapping_chords_hold_shift_and_tap_once() {
        let mut pad = Pad::default();
        pad.press(PointerId::Touch(1), &["ShiftLeft".into(), "ArrowUp".into()]);
        pad.taps.clear();
        pad.press(
            PointerId::Touch(2),
            &["ShiftLeft".into(), "ArrowLeft".into()],
        );
        pad.fingers.remove(0);
        let keys = ButtonInput::default();
        let inputs = Inputs(Keyboard(&keys), &mut pad);
        assert!(inputs.held("ShiftLeft"));
        assert!(!inputs.tapped("ShiftLeft"));
        assert!(inputs.tapped("ArrowLeft"));
        assert!(!inputs.held("ArrowUp"));
    }

    #[test]
    fn stick_pressure_tracks_simulated_seconds_across_pause_and_speed_changes() {
        let panel = rumoca_lab::Panel::for_entity("F16").unwrap();
        let mut pad = Pad::default();
        let keys = ButtonInput::default();
        let mut inputs = Inputs(Keyboard(&keys), &mut pad);
        let mut reference = rumoca_lab::gamepad::Sticks::default();
        for (raw, speed, dt) in [
            (-1., 0.25, 0.01),
            (1., 0., 0.),
            (0.6, 0., 0.),
            (0.6, 2., 0.08),
        ] {
            inputs.1.controller.sticks.set(&[raw; 4]);
            reference.set(&[raw; 4]);
            if dt > 0. {
                reference.sample(dt);
            }
            assert_eq!(inputs.advance(&panel, 0.04, speed), dt);
            for key in ["PadLeftUp", "PadRightDown", "PadRightLeft", "PadLeftRight"] {
                assert_eq!(inputs.pressure(key), reference.pressure(key));
            }
        }
    }
}
