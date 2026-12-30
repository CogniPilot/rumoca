// The browser supplies the measured instrument layout and owns its accessible controls.
// Bevy draws the changing instrument text in a transparent surface over those slots.
use bevy::{
    prelude::*,
    text::{LineHeight, TextLayoutInfo},
    window::CompositeAlphaMode,
    winit::{UpdateMode, WinitSettings},
};
use serde::Deserialize;
use std::{
    cell::{Cell, RefCell},
    time::Duration,
};
use wasm_bindgen::prelude::*;

#[derive(Deserialize)]
struct Label {
    text: String,
    x: f32,
    y: f32,
    width: f32,
    size: f32,
    leading: f32,
    color: [u8; 3],
    title: bool,
}

thread_local! {
    static LABELS: RefCell<Option<Vec<Label>>> = const { RefCell::new(None) };
    static READY: Cell<bool> = const { Cell::new(false) };
}

#[wasm_bindgen]
pub fn start_hud(canvas: String) {
    let mode = UpdateMode::reactive_low_power(Duration::from_millis(50));
    App::new()
        .insert_resource(WinitSettings {
            focused_mode: mode,
            unfocused_mode: mode,
        })
        .insert_resource(ClearColor(Color::NONE))
        .add_plugins(DefaultPlugins.set(WindowPlugin {
            primary_window: Some(Window {
                canvas: Some(canvas),
                fit_canvas_to_parent: true,
                transparent: true,
                composite_alpha_mode: CompositeAlphaMode::PreMultiplied,
                prevent_default_event_handling: false,
                ..default()
            }),
            ..default()
        }))
        .add_systems(Startup, mount)
        .add_systems(Update, update_instruments)
        .add_systems(Last, acknowledge_layout)
        .run();
}

#[wasm_bindgen]
pub fn set_hud_labels(json: &str) -> Result<(), JsError> {
    let labels = serde_json::from_str(json)?;
    LABELS.with(|next| *next.borrow_mut() = Some(labels));
    Ok(())
}

#[wasm_bindgen]
pub fn hud_ready() -> bool {
    READY.with(Cell::get)
}

#[derive(Resource)]
struct InstrumentFonts {
    title: Handle<Font>,
    telemetry: Handle<Font>,
}

fn mount(mut commands: Commands, mut fonts: ResMut<Assets<Font>>) {
    let load = |data: &[u8]| Font::from_bytes(data.to_vec());
    commands.insert_resource(InstrumentFonts {
        title: fonts.add(load(include_bytes!(
            "../assets/fonts/LiberationSerif-Regular.ttf"
        ))),
        telemetry: fonts.add(load(include_bytes!(
            "../assets/fonts/LiberationMono-Regular.ttf"
        ))),
    });
    commands.spawn(Camera2d);
}

fn update_instruments(
    mut commands: Commands,
    fonts: Res<InstrumentFonts>,
    mut slots: Local<Vec<Entity>>,
) {
    let Some(labels) = LABELS.with(|next| next.take()) else {
        return;
    };
    while slots.len() > labels.len() {
        commands.entity(slots.pop().unwrap()).despawn();
    }
    for (index, label) in labels.into_iter().enumerate() {
        let components = (
            Node {
                position_type: PositionType::Absolute,
                left: px(label.x),
                top: px(label.y),
                width: px(label.width),
                ..default()
            },
            Text::new(label.text),
            TextFont {
                font: if label.title {
                    fonts.title.clone()
                } else {
                    fonts.telemetry.clone()
                }
                .into(),
                font_size: bevy::text::FontSize::Px(label.size),
                ..default()
            },
            LineHeight::Px(label.leading),
            TextColor(Color::srgb_u8(
                label.color[0],
                label.color[1],
                label.color[2],
            )),
        );
        if let Some(&entity) = slots.get(index) {
            commands.entity(entity).insert(components);
        } else {
            slots.push(commands.spawn(components).id());
        }
    }
}

fn acknowledge_layout(labels: Query<&TextLayoutInfo, With<Text>>) {
    if labels.iter().any(|label| !label.glyphs.is_empty()) {
        READY.with(|ready| ready.set(true));
    }
}
