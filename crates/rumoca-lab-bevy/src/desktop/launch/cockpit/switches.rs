//! Hit-test only the controlled panel and feed its gestures through the same
//! input resolver as the keyboard and touchscreen.
use super::super::{controls::Keyboard, pad::Pad, view::Look};
use super::{Display, Instruments, Picker, Screen, SimulationCamera};
use bevy::{
    picking::mesh_picking::ray_cast::{MeshRayCast, MeshRayCastSettings},
    prelude::*,
};
use rumoca_lab::{
    Buttons,
    deck::{self, Face as Key, TRANSPORT_KEYS, TRANSPORT_SLOTS},
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Face {
    Key(Key),
    Transport(usize),
    Reel(usize),
    Indicator,
}

impl Face {
    pub(super) fn named(name: &str) -> Option<Self> {
        match name {
            deck::TAPE_WINDOW => Some(Self::Transport(0)),
            deck::TAPE_INDICATOR => Some(Self::Indicator),
            deck::TAPE_SUPPLY => Some(Self::Reel(0)),
            deck::TAPE_TAKE_UP => Some(Self::Reel(1)),
            _ => Key::named(name).map(Self::Key).or_else(|| {
                TRANSPORT_KEYS
                    .iter()
                    .position(|(mesh, _)| *mesh == name)
                    .map(Self::Transport)
            }),
        }
    }

    fn slot(self) -> usize {
        match self {
            Self::Key(key) => key.slot(),
            Self::Transport(k) => TRANSPORT_SLOTS[k],
            Self::Reel(_) | Self::Indicator => TRANSPORT_SLOTS[0],
        }
    }
}

#[derive(Component)]
pub(super) struct Switch {
    face: Face,
    material: Handle<StandardMaterial>,
    home: Transform,
    axis: Vec3,
}

impl Switch {
    pub(super) fn install(
        face: Face,
        mut entity: EntityCommands,
        original: &MeshMaterial3d<StandardMaterial>,
        pose: &Transform,
        materials: &mut Assets<StandardMaterial>,
    ) {
        let Some(source) = materials.get(&original.0) else {
            return;
        };
        let axis = match face {
            Face::Key(key) => Vec3::from(key.travel(1.)),
            Face::Transport(_) => Vec3::from(deck::cassette_key_axis()),
            Face::Indicator | Face::Reel(_) => Vec3::ZERO,
        };
        let material = materials.add(source.clone());
        entity.insert((
            MeshMaterial3d(material.clone()),
            Self {
                face,
                material,
                home: *pose,
                axis,
            },
        ));
    }
}

fn pick(
    ray: Ray3d,
    raycast: &mut MeshRayCast,
    keys: &Query<&Switch>,
    surfaces: &Query<&Display>,
) -> usize {
    let filter = |entity| {
        keys.get(entity)
            .is_ok_and(|key| !matches!(key.face, Face::Key(Key::Lens(_))))
            || surfaces.get(entity).is_ok_and(|display| {
                matches!(
                    display.surface,
                    deck::Surface::ConsoleLeft | deck::Surface::ConsoleRight
                )
            })
    };
    let options = MeshRayCastSettings::default().with_filter(&filter);
    raycast
        .cast_ray(ray, &options)
        .first()
        .and_then(|(entity, hit)| {
            if let Ok(key) = keys.get(*entity) {
                return Some(key.face.slot());
            }
            let surface = surfaces.get(*entity).ok()?.surface;
            surface.console_key(hit.uv?.y)
        })
        .unwrap_or_default()
}

fn shortcut(keys: &ButtonInput<KeyCode>) -> Option<usize> {
    use KeyCode::*;
    if keys.any_pressed([
        ControlLeft,
        ControlRight,
        AltLeft,
        AltRight,
        SuperLeft,
        SuperRight,
    ]) {
        return None;
    }
    let shift = keys.any_pressed([ShiftLeft, ShiftRight]);
    let keyboard = Keyboard(keys);
    deck::SHORTCUTS.iter().find_map(|&(key, shifted, button)| {
        (shift == shifted && keyboard.tapped(key)).then_some(button)
    })
}

fn transport_index(slot: usize) -> Option<usize> {
    TRANSPORT_SLOTS.iter().position(|&address| address == slot)
}

#[derive(Default)]
pub(super) struct Pointer {
    origin: Vec2,
    held: Option<&'static str>,
}

impl Pointer {
    fn update(
        &mut self,
        panel: &mut deck::Deck,
        mouse: &ButtonInput<MouseButton>,
        cursor: Option<Vec2>,
    ) -> Option<usize> {
        if let Some(at) = cursor
            && mouse.just_pressed(MouseButton::Left)
        {
            panel.pressed = panel.hover;
            self.origin = at;
            self.held = panel.hold(panel.pressed);
        }
        let selected = cursor
            .filter(|_| panel.pressed != 0 && mouse.just_released(MouseButton::Left))
            .and_then(|at| {
                deck::panel_gesture(
                    panel.pressed,
                    panel.hover,
                    self.held.is_some(),
                    self.origin.to_array(),
                    at.to_array(),
                )
            });
        if cursor.is_none() || !mouse.pressed(MouseButton::Left) || panel.pressed == 0 {
            panel.pressed = 0;
            self.held = None;
        }
        selected
    }
}

pub(super) fn input(
    mut state: ResMut<Instruments>,
    mut pad: ResMut<Pad>,
    mut picker: ResMut<Picker>,
    look: Res<Look>,
    camera: Single<(&Camera, &GlobalTransform), With<SimulationCamera>>,
    window: Single<&Window, With<bevy::window::PrimaryWindow>>,
    mouse: Res<ButtonInput<MouseButton>>,
    mut pointer: Local<Pointer>,
    keyboard: Res<ButtonInput<KeyCode>>,
    keys: Query<&Switch>,
    surfaces: Query<&Display>,
    mut raycast: MeshRayCast,
) {
    state.attached = picker.screen == Screen::Running && look.seated() && !keys.is_empty();
    let enabled = state.attached && !picker.paused && window.focused;
    let active = enabled && !pad.over_widget();
    let cursor = window.cursor_position().filter(|_| active);
    let ray = cursor.and_then(|p| camera.0.viewport_to_world(camera.1, p).ok());
    let hover = ray.map_or(0, |r| pick(r, &mut raycast, &keys, &surfaces));
    let panel = &mut state.panel;
    let was = (panel.hover, panel.pressed);
    panel.hover = hover;
    let tapped = pointer.update(panel, &mouse, cursor);
    let key = tapped.or_else(|| enabled.then(|| shortcut(&keyboard)).flatten());
    let code = key.and_then(|button| {
        if let Some(index) = transport_index(button) {
            picker.overlay.transport(index as u8);
            None
        } else {
            panel.activate(button)
        }
    });
    pad.cockpit_button(
        code.or(pointer.held),
        panel.pressed != 0 || tapped.is_some(),
    );
    if was != (panel.hover, panel.pressed) || key.is_some() {
        state.changed = true;
    }
}

pub(super) fn lights(
    state: Res<Instruments>,
    runtime: Res<super::Runtime>,
    picker: Res<Picker>,
    window: Query<&Window, With<bevy::window::PrimaryWindow>>,
    mut keys: Query<(&Switch, &mut Transform)>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    if keys.is_empty() || state.owner.is_none() || runtime.controls().is_none() {
        return;
    }
    let read = |key: &str| runtime.read(key).unwrap_or_default();
    let tape = picker.overlay.station.as_ref().map_or([0.; 8], |station| {
        let playback = runtime.audio.as_ref().map(|a| &a.music);
        let audible = !picker.paused && window.single().is_ok_and(|w| w.focused);
        station.pose(
            playback,
            audible,
            transport_index(state.panel.pressed).unwrap_or(0),
        )
    });
    for (key, mut pose) in &mut keys {
        let color = match key.face {
            Face::Key(face) => {
                let light = state.panel.light(face.slot(), &read);
                let rgb = if matches!(face, Key::Legend(_)) {
                    light.ink
                } else {
                    light.key
                };
                let at = key.home.translation + key.axis * light.travel;
                if pose.translation != at {
                    pose.translation = at;
                }
                LinearRgba::rgb(rgb[0], rgb[1], rgb[2])
            }
            Face::Indicator => {
                let light = deck::COCKPIT;
                LinearRgba::rgb(
                    light.tapeRed * tape[7],
                    light.tapeGreen * tape[7],
                    light.tapeBlue * tape[7],
                )
            }
            Face::Reel(i) => {
                let rotation = key.home.rotation * Quat::from_rotation_y(tape[i]);
                if pose.rotation != rotation {
                    pose.rotation = rotation;
                }
                continue;
            }
            Face::Transport(i) => {
                if i > 0 {
                    let at = key.home.translation + key.axis * tape[i + 1];
                    if pose.translation != at {
                        pose.translation = at;
                    }
                }
                continue;
            }
        };
        if materials
            .get(&key.material)
            .is_some_and(|m| m.emissive != color)
            && let Some(mut mat) = materials.get_mut(&key.material)
        {
            mat.emissive = color;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn taps_require_a_nearby_release_on_the_original_control() {
        let mut panel = deck::Deck::default();
        let mut pointer = Pointer::default();
        let mut mouse = ButtonInput::default();
        let left = MouseButton::Left;
        for (over, cursor, expected) in [
            (69, Some(Vec2::new(2., 4.)), Some(69)),
            (69, Some(Vec2::new(3., 4.)), None),
            (68, Some(Vec2::ZERO), None),
            (69, None, None),
        ] {
            panel.hover = 69;
            mouse.press(left);
            assert_eq!(pointer.update(&mut panel, &mouse, Some(Vec2::ZERO)), None);
            assert_eq!(panel.pressed, 69);
            mouse.clear();
            mouse.release(left);
            panel.hover = over;
            assert_eq!(pointer.update(&mut panel, &mouse, cursor), expected);
            assert_eq!(panel.pressed, 0);
            mouse.clear();
        }
    }

    #[test]
    fn held_controls_start_on_press_and_never_tap_on_release() {
        let mut panel = deck::Deck::default();
        panel.update(&|name| f32::from(name == "match.armed"));
        panel.hover = 7;
        let mut pointer = Pointer::default();
        let mut mouse = ButtonInput::default();
        let at = Some(Vec2::ONE);
        mouse.press(MouseButton::Left);
        assert_eq!(pointer.update(&mut panel, &mouse, at), None);
        assert_eq!(pointer.held, Some("KeyR"));
        mouse.clear();
        mouse.release(MouseButton::Left);
        assert_eq!(pointer.update(&mut panel, &mouse, at), None);
        assert_eq!(pointer.held, None);
        mouse.clear();
        mouse.press(MouseButton::Left);
        assert_eq!(pointer.update(&mut panel, &mouse, at), None);
        assert_eq!(pointer.held, Some("KeyR"));
        mouse.clear();
        assert_eq!(pointer.update(&mut panel, &mouse, None), None);
        assert_eq!(pointer.held, None);
        assert_eq!(panel.pressed, 0);
    }

    #[test]
    fn deck_shortcuts_use_the_physical_panel_actions_once_per_press() {
        let mut deck = deck::Deck::default();
        let mut keys = ButtonInput::default();
        keys.press(KeyCode::KeyI);
        deck.activate(shortcut(&keys).unwrap());
        assert!(deck.screens[1].showing(deck::Page::Guidance));
        assert!(!deck.lamp);
        keys.clear();
        assert_eq!(shortcut(&keys), None);
        for side in [KeyCode::ShiftLeft, KeyCode::ShiftRight] {
            let mut keys = ButtonInput::default();
            keys.press(side);
            keys.press(KeyCode::KeyI);
            deck.activate(shortcut(&keys).unwrap());
            assert!(deck.screens[1].showing(deck::Page::Guidance));
            assert_eq!(deck.lamp, side == KeyCode::ShiftLeft);
            keys.press(KeyCode::ControlLeft);
            assert_eq!(shortcut(&keys), None);
        }
    }

    #[test]
    fn cassette_meshes_select_the_generated_controls_without_triggering_a_flight_switch() {
        for (index, (mesh, hint)) in TRANSPORT_KEYS.iter().enumerate() {
            assert!(!hint.is_empty());
            let face = Face::named(mesh).unwrap();
            assert_eq!(transport_index(face.slot()), Some(index));
            assert!(face.slot() > deck::KEYS + deck::LAMPS);
        }
        assert_eq!(Face::named("DeckTapeSupply"), Some(Face::Reel(0)));
        assert_eq!(Face::named("DeckTapeTakeUp"), Some(Face::Reel(1)));
        assert_eq!(
            Face::named("DeckTapeGlass").unwrap().slot(),
            TRANSPORT_SLOTS[0]
        );
        assert_eq!(
            Face::named("DeckTapeLight").unwrap().slot(),
            TRANSPORT_SLOTS[0]
        );
        assert!(Face::named("DeckTapeMissing").is_none());
    }
}
