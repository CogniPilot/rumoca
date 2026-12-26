//! The menu and the active scene share a Picker, so changing a panel never restarts the scene.
use super::{
    Action, Catalog, Picker, instruments, menu, pad,
    ui::{self, CARD, EDGE, FIELD, MINT, MUTED, SELECT, TEXT, button, full, label, row},
};
use bevy::prelude::*;
use rumsim_bevy::hud::Id;
use rumsim_session::Panel;

#[derive(Default)]
pub(super) struct Display {
    pub section: Option<Id>,
    pub page: usize,
    pub compact: bool,
    pub telemetry: bool,
    pub stats: bool,
    pub timeline: bool,
    pub freeze: bool,
    pub clear: u32,
    pub reset: u32,
    pub view: u8,
    pub camera_reset: u32,
}

impl Display {
    pub fn leave(&mut self) {
        *self = Self {
            stats: self.stats,
            telemetry: self.telemetry,
            ..default()
        };
    }
    fn toggle(&mut self, id: Id) {
        self.section = (self.section != Some(id)).then_some(id);
        self.page = 0;
    }
    fn restore(&mut self) {
        self.compact = false;
        self.telemetry = false;
        self.stats = false;
        self.timeline = false;
        self.freeze = false;
        self.clear += 1;
        self.reset_view();
    }
    fn reset_view(&mut self) {
        self.view = 0;
        self.camera_reset += 1;
    }
}

impl Picker {
    pub(super) fn hud(&mut self, id: Id, catalog: &Catalog) {
        let d = &mut self.overlay;
        match id {
            Id::Controls | Id::Instruments | Id::Settings | Id::Menu => d.toggle(id),
            Id::Minimize => d.compact = !d.compact,
            Id::Close => d.section = None,
            Id::Telemetry => {
                d.telemetry = !d.telemetry;
                d.compact = false;
            }
            Id::Stats => {
                d.stats = !d.stats;
                d.compact = false;
            }
            Id::Timeline => {
                d.timeline = !d.timeline;
                d.freeze = false;
                d.section = None;
            }
            Id::Freeze => d.freeze = !d.freeze,
            Id::Clear => d.clear += 1,
            Id::Pause => self.paused = !self.paused,
            Id::Respawn => d.reset += 1,
            Id::CycleCamera => d.view = (d.view + 1) % 3,
            Id::ResetCamera => d.reset_view(),
            Id::Defaults => d.restore(),
            Id::Training => menu::browse(&catalog.host.web_url, &id.widget().href),
            Id::Renderer => self.renderer = menu::next_renderer(self.renderer),
            Id::MainMenu => self.apply(Action::Back, catalog),
            Id::Root | Id::Header => {}
        }
    }

    fn active(&self, id: Id) -> bool {
        match id {
            Id::Pause => self.paused,
            Id::Telemetry => self.overlay.telemetry,
            Id::Stats => self.overlay.stats,
            Id::Timeline => self.overlay.timeline,
            Id::Freeze => self.overlay.freeze,
            _ => self.overlay.section == Some(id),
        }
    }

    fn command(&self, p: &mut ChildSpawnerCommands, id: Id) {
        let on = self.active(id);
        let mut name = id.caption(on);
        if id == Id::Renderer {
            name.push_str(&format!("   {}", menu::renderer_label(self.renderer)));
        } else if id == Id::CycleCamera {
            let view = ["Orbit", "On board", "Overview"][self.overlay.view as usize];
            name.push_str(&format!("   {view}"));
        } else if id.widget().role == "toggle" && id.widget().active_label.is_empty() {
            name.push_str(if on { "   On" } else { "   Off" });
        }
        full(
            p,
            &name,
            Action::Hud(id),
            if on { SELECT } else { FIELD },
            if on { MINT } else { TEXT },
            36.,
        );
    }
}

pub(super) fn card(width: f32) -> (Node, BackgroundColor, BorderColor) {
    (
        Node {
            width: px(width),
            max_width: percent(96),
            flex_direction: FlexDirection::Column,
            padding: UiRect::all(px(12)),
            row_gap: px(6),
            border: UiRect {
                left: px(3),
                ..UiRect::all(px(1))
            },
            border_radius: BorderRadius::all(px(7)),
            ..default()
        },
        BackgroundColor(CARD.with_alpha(0.95)),
        BorderColor {
            left: Color::srgb_u8(245, 169, 65),
            ..BorderColor::all(EDGE)
        },
    )
}

fn drawer(
    body: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    controls: Option<&Panel>,
    size: usize,
    id: Id,
) {
    body.spawn(row()).with_children(|r| {
        r.spawn(Node {
            flex_grow: 3.,
            ..default()
        })
        .with_child(label(&id.widget().label, 17., MINT));
        button(
            r,
            &Id::Close.widget().label,
            Action::Hud(Id::Close),
            FIELD,
            TEXT,
            32.,
        );
    });
    let item = &c.entities[s.entity];
    if id == Id::Controls {
        body.spawn(label("Drag to orbit  |  Scroll to zoom", 14., MUTED));
        if let Some(panel) = controls {
            pad::rows(body, panel, s.overlay.page, size);
        } else if item.id == "none" {
            body.spawn(label("W A S D   Move    Q E   Down / up", 14., TEXT));
        } else if item.rig.is_some() {
            body.spawn(label(
                "W A S D   Walk    R   Reset    V   Camera",
                14.,
                TEXT,
            ));
        } else if item.panel.is_some() {
            body.spawn(label("Waiting for the first simulation frame", 14., MUTED));
        }
    }
    for id in id.children() {
        if id == Id::Respawn && controls.is_none() {
            continue;
        }
        if item.rig.is_some() && matches!(id, Id::CycleCamera | Id::ResetCamera) {
            continue;
        }
        s.command(body, id);
    }
}

pub(super) fn render(
    root: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    controls: Option<&Panel>,
    size: usize,
) {
    root.spawn(card(404.))
        .with_children(|p| ui::heading(p, s, c));
    root.spawn(Node {
        position_type: PositionType::Absolute,
        left: px(16),
        bottom: px(16),
        width: px(432),
        max_width: percent(96),
        row_gap: px(5),
        flex_direction: FlexDirection::Column,
        ..default()
    })
    .with_children(|dock| {
        if let Some(id) = s.overlay.section {
            dock.spawn(card(432.))
                .with_children(|p| drawer(p, s, c, controls, size, id));
        }
        let (mut base, bg, border) = card(432.);
        base.flex_direction = FlexDirection::Row;
        base.padding = UiRect::all(px(5));
        base.column_gap = px(3);
        dock.spawn((base, bg, border)).with_children(|tabs| {
            for id in Id::Root.children() {
                let tint = if s.active(id) { SELECT } else { CARD };
                button(tabs, &id.widget().label, Action::Hud(id), tint, TEXT, 38.);
            }
        });
    });
    if s.overlay.timeline {
        instruments::timeline(root, s);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn tabs_and_shortcuts_follow_the_modelica_layout() {
        assert_eq!(
            Id::Root.children(),
            [Id::Controls, Id::Instruments, Id::Settings, Id::Menu]
        );
        assert_eq!(Id::key_binding(KeyCode::KeyP), Some(Id::Pause));
        assert_eq!(Id::key_binding(KeyCode::KeyH), Some(Id::Controls));
        assert_eq!(Id::key_binding(KeyCode::Home), Some(Id::Respawn));
        assert!(Id::Menu.children().contains(&Id::Training));
        assert!(Id::Instruments.children().contains(&Id::Timeline));
    }
}
