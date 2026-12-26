//! The menu and the active scene share a Picker, so changing a panel never restarts the scene.
use super::{
    Action, Catalog, Picker, drawer, instruments, menu, navigation,
    preferences::Preferences,
    ui::{self, CARD, EDGE, FIELD, MINT, SELECT, TEXT, button, full},
};
use bevy::prelude::*;
use rumoca_view::actions::Id;
use rumoca_view::{Panel, actions::LAYOUT};

#[derive(Default)]
pub(super) struct Display {
    pub section: Option<Id>,
    pub page: usize,
    pub compact: bool,
    pub preferences: Preferences,
    pub sticks: bool,
    pub compass: bool,
    pub map: bool,
    pub chart: rumoca_view::chart::View,
    pub physics: bool,
    pub timeline: bool,
    pub freeze: bool,
    pub window: rumoca_view::timing::Window,
    pub clear: u32,
    pub reset: u32,
    pub view: u8,
    pub camera_reset: u32,
}

impl Display {
    pub fn leave(&mut self) {
        *self = Self {
            preferences: std::mem::take(&mut self.preferences),
            ..default()
        };
    }
    fn toggle(&mut self, id: Id) {
        self.section = (self.section != Some(id)).then_some(id);
        self.page = 0;
    }
    fn restore(&mut self) {
        self.compact = false;
        self.preferences = default();
        self.sticks = false;
        self.compass = false;
        self.map = false;
        self.physics = false;
        self.timeline = false;
        self.freeze = false;
        self.window = default();
        self.chart = default();
        self.clear += 1;
        self.reset_view();
    }
    pub fn speed(&self) -> f64 {
        self.preferences.value(Id::Speed).parse().unwrap_or(1.)
    }
    pub fn reset_view(&mut self) {
        self.view = 0;
        self.camera_reset += 1;
    }
}

impl Picker {
    pub(super) fn hud(&mut self, id: Id, catalog: &Catalog) {
        let d = &mut self.overlay;
        match id {
            Id::Controls
            | Id::Instruments
            | Id::Settings
            | Id::Menu
            | Id::Keyboard
            | Id::Shortcuts
            | Id::Spawn
            | Id::View
            | Id::Graphics
            | Id::Environment
            | Id::Audio => d.toggle(id),
            Id::Back => {
                d.section = d.section.and_then(Id::parent);
                d.page = 0;
            }
            Id::Sticks => {
                d.sticks = !d.sticks;
                d.compact = false;
            }
            Id::Compass => d.compass = !d.compass,
            Id::Map => {
                d.map = !d.map;
                d.section = None;
            }
            Id::Physics => d.physics = !d.physics,
            Id::Quality | Id::Speed | Id::Sky | Id::Wind | Id::Volume => d.preferences.advance(id),
            Id::Sound | Id::Radio => {}
            Id::Minimize => d.compact = !d.compact,
            Id::Close => d.section = None,
            Id::Telemetry => {
                d.preferences.telemetry = !d.preferences.telemetry;
                d.compact = false;
            }
            Id::Stats => {
                d.preferences.stats = !d.preferences.stats;
                d.compact = false;
            }
            Id::Timeline => {
                d.timeline = !d.timeline;
                d.freeze = false;
                d.section = None;
            }
            Id::Freeze => d.freeze = !d.freeze,
            Id::Clear => {
                d.clear += 1;
                d.freeze = false;
            }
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

    pub(super) fn supports(&self, c: &Catalog, id: Id, controls: Option<&Panel>) -> bool {
        let item = &c.entities[self.entity];
        let world = &c.worlds[self.world];
        if item.rig.is_some() && matches!(id, Id::CycleCamera | Id::ResetCamera) {
            return false;
        }
        match id.widget().requires_service {
            "" => true,
            "map" => !world.spawn_points.is_empty(),
            "commands" => controls.is_some_and(|p| !p.shortcuts().is_empty()),
            "session" => controls.is_some() || (id == Id::Pause && item.rig.is_some()),
            "pose" => true,
            "water" => world.preview.ground == "water" || world.preview.water_height.is_some(),
            _ => false,
        }
    }

    pub(super) fn active(&self, id: Id) -> bool {
        match id {
            Id::Pause => self.paused,
            Id::Physics => self.overlay.physics,
            Id::Compass => self.overlay.compass,
            Id::Sticks => self.overlay.sticks,
            Id::Map => self.overlay.map,
            Id::Telemetry => self.overlay.preferences.telemetry,
            Id::Stats => self.overlay.preferences.stats,
            Id::Timeline => self.overlay.timeline,
            Id::Freeze => self.overlay.freeze,
            _ => {
                self.overlay.section == Some(id)
                    || self.overlay.section.and_then(Id::parent) == Some(id)
            }
        }
    }

    pub(super) fn command(&self, p: &mut ChildSpawnerCommands, id: Id) {
        let on = self.active(id);
        let mut name = id.caption(on);
        if id.widget().choice_source == "renderers" {
            name.push_str(&format!("   {}", menu::renderer_label(self.renderer)));
        } else if id == Id::CycleCamera {
            let view = ["Orbit", "On board", "Overview"][self.overlay.view as usize];
            name.push_str(&format!("   {view}"));
        } else if let Some(choice) = self.overlay.preferences.choice(id) {
            name.push_str(&format!("   {}", choice.label));
        } else if id.widget().role == rumoca_view::actions::Role::Group {
            name.push_str("   >");
        } else if id.widget().role == rumoca_view::actions::Role::Toggle
            && id.widget().active_label.is_empty()
        {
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
            padding: UiRect::all(px(LAYOUT.panel_inset)),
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

pub(super) fn render(
    root: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    controls: Option<&Panel>,
    viewport: ui::Viewport,
    server: &AssetServer,
) {
    let drawer = s.overlay.section.is_some();
    let stacked = viewport.stacked;
    let timeline = s.overlay.timeline && !(stacked && drawer);
    let navigation = !drawer || !stacked;
    let occupied = drawer || timeline || s.overlay.map;
    if !(occupied && stacked) {
        root.spawn(card(LAYOUT.heading_width)).with_children(|p| {
            ui::heading(p, s, c);
            drawer::shortcuts(p, s, c, controls);
        });
    }
    if navigation
        && (!timeline
            || viewport.size.y
                > LAYOUT.min_map_height + LAYOUT.min_timeline_height + 3. * LAYOUT.margin)
    {
        navigation::render(root, s, c, server);
    }
    root.spawn(Node {
        position_type: PositionType::Absolute,
        left: px(LAYOUT.margin),
        bottom: px(LAYOUT.margin),
        width: px(LAYOUT.dock_width),
        max_width: percent(96),
        row_gap: px(5),
        flex_direction: FlexDirection::Column,
        ..default()
    })
    .with_children(|dock| {
        if let Some(id) = s.overlay.section {
            dock.spawn(card(LAYOUT.dock_width))
                .with_children(|p| drawer::render(p, s, c, controls, viewport.rows, id));
        }
        let (mut base, bg, border) = card(LAYOUT.dock_width);
        base.flex_direction = FlexDirection::Row;
        base.padding = UiRect::all(px(5));
        base.column_gap = px(LAYOUT.tab_gap);
        dock.spawn((base, bg, border)).with_children(|tabs| {
            for id in Id::Root.children() {
                let tint = if s.active(id) { SELECT } else { CARD };
                button(
                    tabs,
                    id.widget().label,
                    Action::Hud(id),
                    tint,
                    TEXT,
                    LAYOUT.tab_height,
                );
            }
        });
    });
    if timeline {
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
        assert_eq!(Id::key_binding("KeyP"), Some(Id::Pause));
        assert_eq!(Id::key_binding("KeyH"), Some(Id::Controls));
        assert_eq!(Id::key_binding("Home"), Some(Id::Respawn));
        assert!(Id::Menu.children().contains(&Id::Training));
        assert!(Id::Instruments.children().contains(&Id::Timeline));
    }
}
