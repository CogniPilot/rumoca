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
use rumoca_view::{Buttons, Chord, Panel};
use std::collections::BTreeSet;

#[derive(Default, Resource)]
pub(super) struct Pad {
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

    fn held(&self, key: &str) -> bool {
        self.fingers
            .iter()
            .any(|(_, buttons)| buttons.iter().any(|k| k == key))
    }

    pub fn active(&self) -> bool {
        !self.fingers.is_empty()
    }
}

pub(super) struct Inputs<'a>(pub Keyboard<'a>, pub &'a Pad);

impl Buttons for Inputs<'_> {
    fn held(&self, code: &str) -> bool {
        self.0.held(code) || self.1.held(code)
    }

    fn tapped(&self, code: &str) -> bool {
        self.0.tapped(code) || self.1.taps.contains(code)
    }
}

pub(super) fn release(
    picker: Res<Picker>,
    pointers: Query<(&PointerId, &PointerPressState)>,
    windows: Query<&Window>,
    mut pad: ResMut<Pad>,
) {
    if picker.screen != Screen::Running
        || picker.overlay.section != Some(rumoca_view::actions::Id::Controls)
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

fn key_button(parent: &mut ChildSpawnerCommands, chord: &Chord) {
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
        .with_child(label(&chord.label, 14., TEXT));
}

pub(super) fn rows(body: &mut ChildSpawnerCommands, panel: &Panel, page: usize, size: usize) {
    let rows = panel.shortcuts();
    let pages = rows.len().div_ceil(size).max(1);
    let page = page.min(pages - 1);
    for item in rows.iter().skip(page * size).take(size) {
        body.spawn(row()).with_children(|r| {
            r.spawn(Node {
                flex_grow: 1.,
                flex_basis: px(0),
                ..default()
            })
            .with_child(label(&item.label, 14., MUTED));
            for chord in &item.buttons {
                key_button(r, chord);
            }
        });
    }
    pagination(body, page, pages);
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
        let inputs = Inputs(Keyboard(&keys), &pad);
        assert!(inputs.held("ShiftLeft"));
        assert!(!inputs.tapped("ShiftLeft"));
        assert!(inputs.tapped("ArrowLeft"));
        assert!(!inputs.held("ArrowUp"));
    }
}
