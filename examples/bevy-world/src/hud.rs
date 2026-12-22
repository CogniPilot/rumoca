use bevy::prelude::*;

#[derive(Clone, Copy, Component, Message, PartialEq, Eq)]
pub enum ViewerAction {
    Pause,
    Camera,
    Respawn,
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
            .add_systems(PreUpdate, read_actions.after(bevy::ui::UiSystems::Focus))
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
                        let label = match action {
                            ViewerAction::Pause => "Pause / resume",
                            ViewerAction::Camera => "Camera",
                            ViewerAction::Respawn => "Respawn",
                        };
                        row.spawn((
                            Button,
                            *action,
                            Node {
                                padding: UiRect::axes(px(9), px(4)),
                                ..default()
                            },
                            BackgroundColor(Color::srgb(0.12, 0.28, 0.33)),
                        ))
                        .with_child((Text::new(label), TextFont::from_font_size(14.0)));
                    }
                });
        });
}

fn read_actions(
    buttons: Query<(&Interaction, &ViewerAction), Changed<Interaction>>,
    mut actions: MessageWriter<ViewerAction>,
) {
    for (interaction, action) in &buttons {
        if *interaction == Interaction::Pressed {
            actions.write(*action);
        }
    }
}

fn update_status(state: Res<ViewerHud>, mut status: Single<&mut Text, With<StatusText>>) {
    if state.is_changed() && ***status != state.status {
        ***status = state.status.clone();
    }
}
