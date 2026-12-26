use bevy::{prelude::*, reflect::enums::Enum};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, sync::LazyLock};

include!("hud_ids.rs");

#[derive(Deserialize)]
pub struct Choice {
    pub label: String,
    pub value: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Widget {
    pub label: String,
    #[serde(default)]
    pub key: String,
    #[serde(default)]
    pub active_label: String,
    #[serde(default)]
    pub href: String,
    #[serde(default)]
    pub requires_service: String,
    #[serde(default)]
    pub initial_value: String,
    #[serde(default)]
    pub shortcut: String,
    #[serde(default)]
    pub pinned: bool,
    #[serde(default)]
    pub choices: Vec<Choice>,
    pub role: String,
    section: Id,
    row: usize,
}

static DEFAULTS: LazyLock<BTreeMap<Id, Widget>> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../packages/sim/viewer/gui-actions.json"
    ))
    .expect("compiled Rumoca.GUI.Default actions")
});

impl Id {
    pub fn widget(self) -> &'static Widget {
        &DEFAULTS[&self]
    }
    pub fn children(self) -> Vec<Self> {
        let mut ids: Vec<_> = DEFAULTS
            .iter()
            .filter_map(|(&id, w)| (w.section == self).then_some(id))
            .collect();
        ids.sort_by_key(|id| id.widget().row);
        ids
    }
    pub fn parent(self) -> Option<Id> {
        DEFAULTS
            .get(&self)
            .map(|w| w.section)
            .filter(|id| *id != Self::Root)
    }
    pub fn shortcuts() -> impl Iterator<Item = Id> {
        DEFAULTS
            .iter()
            .filter_map(|(&key, w)| (!w.shortcut.is_empty()).then_some(key))
    }
    pub fn key_binding(key: KeyCode) -> Option<Self> {
        DEFAULTS
            .iter()
            .find_map(|(&id, w)| (w.key == key.variant_name()).then_some(id))
    }
    pub fn caption(self, active: bool) -> String {
        let w = self.widget();
        let mut label = if active && !w.active_label.is_empty() {
            w.active_label.clone()
        } else {
            w.label.clone()
        };
        if !w.key.is_empty() {
            let key = w.key.strip_prefix("Key").unwrap_or(&w.key);
            label.push_str(&format!(" ({key})"));
        }
        label
    }
}

#[derive(Clone, Copy, Component, Message, PartialEq, Eq)]
pub enum ViewerAction {
    Pause,
    Camera,
    Respawn,
}

impl ViewerAction {
    fn definition(self) -> &'static Widget {
        match self {
            Self::Pause => Id::Pause.widget(),
            Self::Camera => Id::CycleCamera.widget(),
            Self::Respawn => Id::Respawn.widget(),
        }
    }

    pub fn just_pressed(self, keys: &ButtonInput<KeyCode>) -> bool {
        let key = &self.definition().key;
        !key.is_empty()
            && keys
                .get_just_pressed()
                .any(|pressed| format!("{pressed:?}") == *key)
    }

    fn label(self) -> String {
        let action = self.definition();
        if action.active_label.is_empty() {
            action.label.clone()
        } else {
            format!("{} / {}", action.label, action.active_label)
        }
    }
}

#[derive(Resource)]
pub struct ViewerHud {
    title: &'static str,
    status: String,
    actions: &'static [ViewerAction],
}

impl ViewerHud {
    pub fn new(title: &'static str, actions: &'static [ViewerAction]) -> Self {
        Self {
            title,
            status: "Starting simulation".into(),
            actions,
        }
    }

    pub fn status(&mut self, text: impl Into<String>) {
        self.status = text.into();
    }
}

#[derive(Component)]
struct StatusText;

#[derive(Component)]
pub struct HudPanel;

pub struct ViewerHudPlugin;

impl Plugin for ViewerHudPlugin {
    fn build(&self, app: &mut App) {
        app.add_message::<ViewerAction>()
            .add_systems(Startup, mount)
            .add_systems(PostUpdate, update_status);
    }
}

fn mount(mut commands: Commands, state: Res<ViewerHud>) {
    commands
        .spawn((
            HudPanel,
            Node {
                position_type: PositionType::Absolute,
                top: px(14),
                left: px(14),
                padding: UiRect::all(px(12)),
                flex_direction: FlexDirection::Column,
                row_gap: px(6),
                ..default()
            },
            BackgroundColor(Color::srgba(0.036, 0.13, 0.17, 0.9)),
        ))
        .with_children(|panel| {
            panel.spawn((Text::new(state.title), TextFont::from_font_size(21.0)));
            panel.spawn((
                Text::new(&state.status),
                TextFont::from_font_size(14.0),
                StatusText,
            ));
            panel
                .spawn(Node {
                    column_gap: px(6),
                    ..default()
                })
                .with_children(|row| {
                    for action in state.actions {
                        row.spawn((
                            Node {
                                padding: UiRect::axes(px(9), px(4)),
                                ..default()
                            },
                            BackgroundColor(Color::srgb(0.12, 0.28, 0.33)),
                        ))
                        .observe(move |event: On<PointerClick>, mut actions: MessageWriter<ViewerAction>| {
                                if event.button == PointerButton::Primary { actions.write(*action); }
                            })
                        .with_child((Text::new(action.label()), TextFont::from_font_size(14.0)));
                    }
                });
        });
}

fn update_status(state: Res<ViewerHud>, mut status: Single<&mut Text, With<StatusText>>) {
    if state.is_changed() && ***status != state.status {
        ***status = state.status.clone();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn session_keys_leave_space_for_vehicle_brakes() {
        let mut keys = ButtonInput::default();
        keys.press(KeyCode::Space);
        assert!(!ViewerAction::Pause.just_pressed(&keys));
        keys.press(KeyCode::KeyP);
        assert!(ViewerAction::Pause.just_pressed(&keys));
        assert!(!ViewerAction::Camera.just_pressed(&keys));
        keys.press(KeyCode::KeyV);
        assert!(ViewerAction::Camera.just_pressed(&keys));
        assert_eq!(ViewerAction::Pause.label(), "Pause / Resume");
    }
}
