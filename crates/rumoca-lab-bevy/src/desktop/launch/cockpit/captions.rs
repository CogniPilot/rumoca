//! Render the controller's key legend and recorded exchange captions as non-interactive overlays.
use super::super::{sound::Tower, ui};
use super::{Instruments, switches};
use bevy::prelude::*;
use rumoca_lab::deck::{PanelPointer, TRANSPORT_KEYS, TRANSPORT_SLOTS};

#[derive(Component)]
enum Caption {
    Key,
    Radio,
}

pub(super) fn register(app: &mut App) {
    app.init_resource::<Tower>()
        .add_systems(Startup, spawn)
        .add_systems(
            Update,
            refresh
                .after(switches::input)
                .after(super::super::sound::listen),
        );
}

fn spawn(mut commands: Commands) {
    for caption in [Caption::Key, Caption::Radio] {
        let mut node = Node {
            position_type: PositionType::Absolute,
            padding: UiRect::axes(px(14.), px(8.)),
            ..default()
        };
        match caption {
            Caption::Key => node.max_width = px(315.),
            Caption::Radio => {
                node.top = px(48.);
                node.left = percent(20.);
                node.max_width = percent(60.);
            }
        }
        commands.spawn((
            caption,
            node,
            ui::label("", 15., ui::TEXT),
            BackgroundColor(ui::CARD.with_alpha(0.94)),
            Visibility::Hidden,
            GlobalZIndex(5),
            Pickable::IGNORE,
        ));
    }
}

fn legend(state: &Instruments) -> &'static str {
    let id = state.panel.hover;
    if !state.attached || id == 0 {
        return "";
    }
    TRANSPORT_SLOTS
        .iter()
        .position(|&key| key == id)
        .map_or_else(|| state.panel.hint(id), |index| TRANSPORT_KEYS[index].1)
}

fn refresh(
    state: Res<Instruments>,
    tower: Res<Tower>,
    window: Single<&Window, With<bevy::window::PrimaryWindow>>,
    scale: Res<UiScale>,
    mut captions: Query<(&Caption, &mut Text, &mut Visibility, &mut Node)>,
) {
    for (kind, mut text, mut visibility, mut node) in &mut captions {
        let value = match kind {
            Caption::Radio => tower.caption(),
            Caption::Key => legend(&state),
        };
        visibility.set_if_neq(if value.is_empty() {
            Visibility::Hidden
        } else {
            Visibility::Inherited
        });
        if text.0 != value {
            text.0 = value.into();
        }
        if !value.is_empty()
            && matches!(kind, Caption::Key)
            && let Some(cursor) = window.cursor_position()
        {
            let width = window.width() / scale.0;
            let height = window.height() / scale.0;
            let pos = PanelPointer {
                clientX: cursor.x / scale.0,
                clientY: cursor.y / scale.0,
                canvasX: 0.,
                canvasY: 0.,
                width,
                height,
                viewportWidth: width,
                viewportHeight: height,
            }
            .project();
            if node.left != px(pos.left) || node.top != px(pos.top) {
                node.left = px(pos.left);
                node.top = px(pos.top);
            }
        }
    }
}
