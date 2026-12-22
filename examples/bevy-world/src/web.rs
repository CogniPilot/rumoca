// The browser owns simulation and navigation. The HUD exchanges presentation
// state and control actions with the host through this small interface.
use crate::hud::{ViewerAction, ViewerHud, ViewerHudPlugin};
use bevy::{
    prelude::*,
    winit::{UpdateMode, WinitSettings},
};
use std::{cell::RefCell, time::Duration};
use wasm_bindgen::prelude::*;

#[derive(Default)]
struct HostState {
    status: Option<String>,
    actions: Vec<u8>,
}

thread_local! {
    static HOST: RefCell<HostState> = RefCell::new(HostState::default());
}

#[wasm_bindgen]
pub fn start_hud(canvas: String) {
    let update = UpdateMode::reactive_low_power(Duration::from_millis(66));
    App::new()
        .insert_resource(WinitSettings {
            focused_mode: update,
            unfocused_mode: update,
        })
        .insert_resource(ClearColor(Color::srgb(0.036, 0.13, 0.17)))
        .insert_resource(ViewerHud::new(
            "Rumoca Sim",
            &[
                ViewerAction::Pause,
                ViewerAction::Camera,
                ViewerAction::Respawn,
            ],
        ))
        .add_plugins(DefaultPlugins.set(WindowPlugin {
            primary_window: Some(Window {
                canvas: Some(canvas),
                fit_canvas_to_parent: true,
                prevent_default_event_handling: false,
                ..default()
            }),
            ..default()
        }))
        .add_plugins(ViewerHudPlugin)
        .add_systems(Startup, |mut commands: Commands| {
            commands.spawn(Camera2d);
        })
        .add_systems(Update, exchange)
        .run();
}

#[wasm_bindgen]
pub fn set_hud_status(status: String) {
    HOST.with(|host| host.borrow_mut().status = Some(status));
}

#[wasm_bindgen]
pub fn take_hud_actions() -> Vec<u8> {
    HOST.with(|host| std::mem::take(&mut host.borrow_mut().actions))
}

fn exchange(mut hud: ResMut<ViewerHud>, mut actions: MessageReader<ViewerAction>) {
    HOST.with(|host| {
        let mut host = host.borrow_mut();
        if let Some(status) = host.status.take() {
            hud.status(status);
        }
        host.actions
            .extend(actions.read().map(|action| match action {
                ViewerAction::Pause => 0,
                ViewerAction::Camera => 1,
                ViewerAction::Respawn => 2,
            }));
    });
}
