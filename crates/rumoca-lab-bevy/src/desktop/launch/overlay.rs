//! The menu and the active scene share a Picker, so changing a panel never restarts the scene.
use super::{
    Action, Catalog, Picker, drawer, instruments, menu, navigation,
    preferences::Preferences,
    ui::{self, CARD, EDGE, FIELD, MINT, SELECT, TEXT, button},
};
use bevy::prelude::*;
use rumoca_lab::actions::{DrawerState, Id, Role, service_available};
use rumoca_lab::{Panel, actions::LAYOUT};

#[derive(Default)]
pub(super) struct Display {
    pub section: Option<Id>,
    pub page: usize,
    pub bank: &'static str,
    pub hidden: bool,
    pub dock_closed: bool,
    pub preferences: Preferences,
    pub station: Option<super::sound::Station>,
    pub station_checked: bool,
    pub sticks: bool,
    pub compass: bool,
    pub map: bool,
    pub show_spawns: bool,
    pub map_tool: usize,
    pub map_compact: bool,
    pub chart: rumoca_lab::chart::View,
    pub physics: bool,
    pub part: Option<(&'static str, usize)>,
    pub part_group: Option<&'static str>,
    changed_layers: Vec<Id>,
    pub timeline: bool,
    pub freeze: bool,
    pub window: rumoca_lab::timing::Window,
    pub clear: u32,
    pub reset: u32,
    pub view: usize,
    pub camera_reset: u32,
}

fn supplies(panel: Option<&Panel>, layer: &str) -> bool {
    panel.is_some_and(|p| {
        (layer == "near" && p.wake.is_some()) || p.paths.iter().any(|s| s.layer == layer)
    })
}

impl Display {
    pub fn leave(&mut self) {
        self.preferences.preview(None);
        *self = Self {
            preferences: std::mem::take(&mut self.preferences),
            ..default()
        };
    }
    pub(super) fn layer(&self, id: Id) -> bool {
        (id.widget().initial_value == "true") != self.changed_layers.contains(&id)
    }

    pub(super) fn toggle_layer(&mut self, id: Id) {
        if let Some(i) = self.changed_layers.iter().position(|&key| key == id) {
            self.changed_layers.remove(i);
        } else {
            self.changed_layers.push(id);
        }
    }
    pub(super) fn toggle(&mut self, id: Id) {
        if id == Id::Back
            && self.section == Some(Id::InspectPart)
            && self.part_group.take().is_some()
        {
            self.page = 0;
            return;
        }
        let state = DrawerState {
            section: self.section,
            folded: self.dock_closed,
            hidden: self.hidden,
        };
        // The native inspector presents a selector in its own drawer.
        let page = matches!(id.widget().role, Role::Group | Role::Tab) || id == Id::InspectPart;
        let next = state.transition(id, page);
        self.hidden = next.hidden;
        self.dock_closed = next.folded;
        if self.section != next.section {
            self.section = next.section;
            self.part_group = None;
            self.page = 0;
        }
    }
    fn restore(&mut self) {
        let checked = |id: Id| id.widget().display(false, true, None, None).checked;
        self.hidden = false;
        self.dock_closed = false;
        self.preferences = default();
        if let Some(station) = &mut self.station {
            station.player.reset();
            station.failed = false;
        }
        self.sticks = checked(Id::Sticks);
        self.compass = checked(Id::Compass);
        self.map = checked(Id::Map);
        self.physics = checked(Id::Physics);
        self.part = None;
        self.part_group = None;
        self.changed_layers.clear();
        self.timeline = checked(Id::Timeline);
        self.freeze = false;
        self.window = default();
        self.show_spawns = false;
        self.map_tool = 0;
        self.map_compact = false;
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
        let id = id.action();
        if matches!(id, Id::Root | Id::Header) {
            return;
        }
        let d = &mut self.overlay;
        d.toggle(id);
        match id {
            Id::Controls
            | Id::Instruments
            | Id::Players
            | Id::InspectPart
            | Id::Diagnostics
            | Id::Settings
            | Id::Display
            | Id::Menu
            | Id::Keyboard
            | Id::Shortcuts
            | Id::Spawn
            | Id::View
            | Id::Graphics
            | Id::Environment
            | Id::Forecast
            | Id::Audio
            | Id::Explorer
            | Id::Npc
            | Id::Radio
            | Id::DockToggle
            | Id::UiVisibility
            | Id::Close
            | Id::Back => {}
            Id::Sticks => d.sticks = !d.sticks,
            Id::Compass => d.compass = !d.compass,
            Id::Map => {
                d.map = !d.map;
                d.map_tool = 0;
            }
            Id::Physics => {
                d.physics = !d.physics;
                d.part = None;
            }
            Id::BodyAxes
            | Id::CollisionShapes
            | Id::WorldCollisionShapes
            | Id::SailPanels
            | Id::RigLines
            | Id::FoilPanels
            | Id::HullSections
            | Id::ShowLoads
            | Id::ShowMoments
            | Id::PanelPressure
            | Id::AirFlow
            | Id::CurrentFlow
            | Id::WaterGrid
            | Id::PartLabels => d.toggle_layer(id),
            Id::Theme
            | Id::Scale
            | Id::Quality
            | Id::Speed
            | Id::Sky
            | Id::Conditions
            | Id::Season
            | Id::Wind
            | Id::WindFrom
            | Id::Waves
            | Id::Volume
            | Id::PilotVoice
            | Id::OwnVoice
            | Id::WingVoice
            | Id::SpeechMode
            | Id::TowerVoice
            | Id::AtcVolume
            | Id::MusicVolume => d.preferences.advance(id),
            Id::WaveLayer => d.preferences.advance_available(id, |layer| {
                supplies(catalog.entities[self.entity].panel.as_ref(), layer)
            }),
            Id::Sound => d.preferences.toggle_sound(),
            Id::Voice => d.preferences.toggle_voice(),
            Id::RadioGenre
            | Id::RadioTrack
            | Id::RadioPlay
            | Id::PreviousTrack
            | Id::NextTrack
            | Id::Shuffle => d.music_control(id),
            Id::Telemetry => d.preferences.toggle_telemetry(),
            Id::TelemetryPosition | Id::TelemetryMotors => d.preferences.toggle_telemetry_field(id),
            Id::Stats => d.preferences.toggle_stats(),
            Id::Timeline => {
                d.timeline = !d.timeline;
                d.freeze = false;
            }
            Id::Freeze => d.freeze = !d.freeze,
            Id::Clear => {
                d.clear += 1;
                d.freeze = false;
            }
            Id::Pause => self.paused = !self.paused,
            Id::Respawn => d.reset += 1,
            Id::CycleCamera => self.cycle_camera(catalog, 1.),
            Id::ResetCamera => d.camera_reset = d.camera_reset.wrapping_add(1),
            Id::Defaults => d.restore(),
            Id::Fidelity => self.cycle_fidelity(catalog),
            Id::Renderer => self.renderer = menu::next_renderer(self.renderer),
            Id::MainMenu => self.apply(Action::Back, catalog),
            Id::Remeasure => self.hardware.apply(super::hardware::Command::Recalibrate),
            Id::Deployment | Id::Execution | Id::Mismatch | Id::Cadence => {}
            Id::Minimize | Id::GraphicsStats | Id::Root | Id::Header => {}
        }
    }

    pub(super) fn supports(&self, c: &Catalog, id: Id, controls: Option<&Panel>) -> bool {
        let item = &c.entities[self.entity];
        let world = &c.worlds[self.world];
        service_available(id.widget().requires_service, |service| match service {
            "deployment" | "execution" | "mismatch" => self.hardware.report(id).is_some(),
            "cadence" => self.scene_report().is_some(),
            "calibration" => self.hardware.warning(),
            "fidelity" => self.fleet.is_none() && self.fidelities(c).next().is_some(),
            "players" => controls.is_some_and(|p| p.has_page_in("players")),
            "map" => !world.spawn_points.is_empty(),
            "commands" => controls.is_some_and(|p| !p.shortcuts().is_empty()),
            "session" => controls.is_some(),
            "previewClock" => item.rig.is_some(),
            "camera" => item.rig.is_none(),
            "atc" => super::sound::Tower::supported(world, controls),
            "voice" => controls.is_some_and(|panel| panel.audio.iter().any(|s| s.voice)),
            "effects" => controls.is_some_and(|panel| !panel.audio.is_empty()),
            "inspection" => controls.is_some_and(|p| p.paths.iter().any(|s| !s.layer.is_empty())),
            "radio" => self.overlay.station.is_some(),
            "pose" => item.id != "none",
            "tachometers" => controls.is_some_and(Panel::has_tachometers),
            "explorer" => true,
            "weather" => world.site.is_some(),
            "openWater" => world.preview.surface().open_water,
            "water" => world.preview.surface().level.is_some(),
            layer => controls.is_some_and(|p| p.paths.iter().any(|s| s.layer == layer)),
        })
    }

    pub(super) fn active(&self, id: Id) -> bool {
        let id = id.action();
        match id {
            Id::DockToggle => !self.overlay.dock_closed,
            Id::UiVisibility => !self.overlay.hidden,
            Id::Sound => self.overlay.preferences.sound(),
            Id::Voice => self.overlay.preferences.voice(),
            Id::RadioPlay => self
                .overlay
                .station
                .as_ref()
                .is_some_and(|s| s.player.playing()),
            Id::Shuffle => self
                .overlay
                .station
                .as_ref()
                .is_some_and(|s| s.player.shuffled()),
            Id::Pause => self.paused,
            Id::Physics => self.overlay.physics,
            Id::BodyAxes
            | Id::CollisionShapes
            | Id::WorldCollisionShapes
            | Id::SailPanels
            | Id::RigLines
            | Id::FoilPanels
            | Id::HullSections
            | Id::ShowLoads
            | Id::ShowMoments
            | Id::PanelPressure
            | Id::AirFlow
            | Id::CurrentFlow
            | Id::WaterGrid
            | Id::PartLabels => self.overlay.layer(id),
            Id::Compass => self.overlay.compass,
            Id::Sticks => self.overlay.sticks,
            Id::Map => self.overlay.map,
            Id::Telemetry => self.overlay.preferences.telemetry(),
            Id::TelemetryPosition | Id::TelemetryMotors => {
                self.overlay.preferences.telemetry_field(id)
            }
            Id::Stats => self.overlay.preferences.stats(),
            Id::Timeline => self.overlay.timeline,
            Id::Freeze => self.overlay.freeze,
            _ => {
                self.overlay.section == Some(id)
                    || self.overlay.section.and_then(Id::parent) == Some(id)
            }
        }
    }

    pub(super) fn command(&self, p: &mut ChildSpawnerCommands, id: Id, c: &Catalog) {
        if id.widget().role == rumoca_lab::actions::Role::Output {
            let text = if id == Id::Cadence {
                self.scene_report()
            } else {
                self.hardware.report(id)
            };
            if let Some(text) = text {
                p.spawn(ui::label(text, 14., TEXT));
            }
            return;
        }
        p.spawn(ui::row())
            .with_children(|r| self.row_command(r, id, None, c));
    }

    pub(super) fn row_command(
        &self,
        p: &mut ChildSpawnerCommands,
        id: Id,
        controls: Option<&Panel>,
        c: &Catalog,
    ) {
        let on = self.active(id);
        let mut name = id.caption(on);
        if id.widget().choice_source == "renderers" {
            name.push_str(&format!("   {}", menu::renderer_label(self.renderer)));
        } else if matches!(id, Id::RadioGenre | Id::RadioTrack)
            && let Some(station) = &self.overlay.station
        {
            let value = if id == Id::RadioGenre {
                station.genre()
            } else {
                &station.player.current().title
            };
            name.push_str(&format!("   {value}"));
        } else if id == Id::InspectPart {
            if let Some((part, _)) = self.overlay.part {
                name.push_str(&format!("   {part}"));
            }
            name.push_str("   >");
        } else if id == Id::CycleCamera {
            let view = self.camera_choice(c).mount.label(self, c);
            name.push_str(&format!("   {view}"));
        } else if let Some(choice) = self
            .overlay
            .preferences
            .available_choice(id, |layer| supplies(controls, layer))
        {
            name.push_str(&format!("   {}", choice.label));
        } else if id.widget().role == rumoca_lab::actions::Role::Group {
            name.push_str("   >");
        } else if id.widget().role == rumoca_lab::actions::Role::Toggle
            && id.widget().active_label.is_empty()
        {
            name.push_str(if on { "   On" } else { "   Off" });
        }
        if !self
            .overlay
            .preferences
            .enabled(id, |layer| supplies(controls, layer))
        {
            p.spawn(ui::label(name, 14., ui::MUTED));
            return;
        }
        button(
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
            border: UiRect::all(px(1)),
            border_radius: BorderRadius::all(px(12)),
            ..default()
        },
        BackgroundColor(CARD.with_alpha(0.95)),
        BorderColor::all(EDGE),
    )
}

type TabImages<'a> = (&'a mut ui::icons::TabIcons, &'a mut Assets<Image>);

fn tab(tabs: &mut ChildSpawnerCommands, picker: &Picker, id: Id, images: &mut TabImages) {
    let brand = id == Id::DockToggle;
    let active = !brand && picker.active(id);
    let palette = super::skin::palette(picker);
    let icon = if brand {
        Some(images.0.mark(images.1, palette))
    } else {
        let ink = super::skin::rgb(if active {
            palette.on_accent
        } else {
            palette.muted
        });
        images.0.image(id, images.1, ink)
    };
    let mut node = Node {
        height: px(LAYOUT.tab_height),
        flex_direction: FlexDirection::Column,
        align_items: AlignItems::Center,
        justify_content: JustifyContent::Center,
        border_radius: BorderRadius::all(px(8)),
        row_gap: px(3),
        ..default()
    };
    if brand {
        node.width = px(LAYOUT.tab_height);
        node.flex_shrink = 0.;
    } else {
        node.flex_grow = 1.;
    }
    let bg = if active { MINT } else { Color::NONE };
    ui::clickable(tabs, Action::Hud(id), bg, node)
        .insert(Name::new(id.caption(picker.active(id))))
        .with_children(|button| {
            if let Some(image) = icon {
                let extent = px(if brand { 34. } else { 20. });
                button.spawn((
                    image,
                    Pickable::IGNORE,
                    Node {
                        width: extent,
                        height: extent,
                        ..default()
                    },
                ));
            }
            if !brand {
                let fg = if active { ui::BASE } else { ui::MUTED };
                button.spawn((
                    ui::label(id.widget().label, 12., fg),
                    Pickable::IGNORE,
                    TextLayout::default().with_no_wrap(),
                ));
            }
        });
}

pub(super) fn render(
    root: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    runtime: &super::live::Runtime,
    viewport: ui::Viewport,
    server: &AssetServer,
    mut images: TabImages,
) {
    if s.overlay.hidden {
        return;
    }
    let controls = runtime.controls();
    let drawer = s.overlay.section.is_some();
    let stacked = viewport.stacked;
    let timeline = s.overlay.timeline && !(stacked && drawer);
    let navigation = !drawer || !stacked;
    let occupied = drawer || timeline || s.overlay.map;
    if !drawer
        && !timeline
        && !s.paused
        && !s.tuning.active()
        && let Some(panel) = controls
    {
        super::transmitter::mount(root, panel, viewport);
    }
    if !(occupied && stacked) {
        drawer::toolbar(root, s, c, controls);
    }
    if navigation
        && (!timeline
            || viewport.size.y
                > LAYOUT.min_map_height + LAYOUT.min_timeline_height + 3. * LAYOUT.margin)
    {
        navigation::render(root, s, c, server, runtime);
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
            dock.spawn(card(LAYOUT.dock_width)).with_children(|p| {
                let rows = if stacked && id == Id::Controls {
                    viewport
                        .rows
                        .min((LAYOUT.compact_controls_height / 48.) as usize)
                } else {
                    viewport.rows
                };
                drawer::render(p, s, c, controls, rows, id)
            });
        }
        let (mut base, bg, border) = card(LAYOUT.dock_width);
        base.flex_direction = FlexDirection::Row;
        let inset = (LAYOUT.dock_height - LAYOUT.tab_height) * 0.5 - 1.;
        base.padding = UiRect::all(px(inset.max(0.)));
        base.column_gap = px(LAYOUT.tab_gap);
        if s.overlay.dock_closed {
            base.width = px(LAYOUT.dock_height);
            base.border_radius = BorderRadius::MAX;
            base.align_self = AlignSelf::Start;
        }
        dock.spawn((base, bg, border)).with_children(|tabs| {
            tab(tabs, s, Id::DockToggle, &mut images);
            if s.overlay.dock_closed {
                return;
            }
            for id in Id::Root
                .children()
                .into_iter()
                .filter(|id| s.supports(c, *id, controls))
            {
                tab(tabs, s, id, &mut images);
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

    fn empty_catalog() -> Catalog {
        Catalog {
            host: <super::super::options::Options as clap::Parser>::parse_from(["rumoca-lab-bevy"])
                .host,
            entities: vec![],
            worlds: vec![],
        }
    }

    fn toolbar(picker: &Picker, catalog: &Catalog) -> World {
        let mut world = World::new();
        world.commands().spawn_empty().with_children(|root| {
            drawer::toolbar(root, picker, catalog, None);
        });
        world.flush();
        world
    }

    #[test]
    fn startup_hides_the_nameplate_and_keeps_fps_independent() {
        let mut catalog = empty_catalog();
        catalog.entities.push(default());
        catalog.entities[0].id = "f16".into();
        catalog.entities[0].name = "F-16".into();
        catalog.worlds.push(default());
        catalog.worlds[0].name = "Purdue Airport".into();
        catalog.worlds[0].spawn_points.push(default());
        let mut picker = Picker::default();
        let mut hidden = toolbar(&picker, &catalog);
        assert_eq!(hidden.query::<&Node>().iter(&hidden).count(), 0);

        picker.hud(Id::GraphicsStats, &catalog);
        let saved = toml::to_string(&picker.overlay.preferences).unwrap();
        let mut picker = Picker::default();
        picker.overlay.preferences = toml::from_str(&saved).unwrap();
        let mut fps = toolbar(&picker, &catalog);
        let node = fps.query::<&Node>().single(&fps).unwrap();
        assert_eq!(node.width, Val::Auto);
        assert_eq!(fps.query::<&Text>().single(&fps).unwrap().0, "— FPS");

        picker.hud(Id::Stats, &catalog);
        picker.hud(Id::Telemetry, &catalog);
        let mut detail = toolbar(&picker, &catalog);
        let labels = detail
            .query::<&Text>()
            .iter(&detail)
            .map(|t| t.0.as_str())
            .collect::<Vec<_>>();
        assert!(labels.contains(&"F-16"));
        assert!(labels.iter().any(|t| t.contains("Purdue Airport")));
        assert!(!labels.contains(&"Collapse"));
        picker.hud(Id::Defaults, &catalog);
        let mut reset = toolbar(&picker, &catalog);
        assert_eq!(reset.query::<&Node>().iter(&reset).count(), 0);
    }

    #[test]
    fn empty_world_keeps_only_the_requested_shortcuts() {
        let mut catalog = empty_catalog();
        catalog.entities.push(default());
        catalog.entities[0].id = "none".into();
        catalog.worlds.push(default());
        let mut picker = Picker::default();
        picker.hud(Id::Telemetry, &catalog);
        let mut unavailable = toolbar(&picker, &catalog);
        assert_eq!(unavailable.query::<&Node>().iter(&unavailable).count(), 0);
        picker.overlay.preferences.switch_pin(Id::MainMenu);
        let mut pinned = toolbar(&picker, &catalog);
        assert_eq!(
            pinned.query::<&Text>().single(&pinned).unwrap().0,
            Id::MainMenu.widget().shortcut
        );
    }

    #[test]
    fn restoring_the_display_leaves_a_paused_session_and_drawer_in_place() {
        let catalog = empty_catalog();
        let mut picker = Picker::default();
        picker.hud(Id::Pause, &catalog);
        let switches = [
            Id::Sound,
            Id::Voice,
            Id::Map,
            Id::Sticks,
            Id::Stats,
            Id::Telemetry,
            Id::TelemetryPosition,
            Id::TelemetryMotors,
            Id::BodyAxes,
            Id::Timeline,
        ];
        for id in switches {
            picker.hud(id, &catalog);
        }
        picker.hud(Id::Instruments, &catalog);
        picker.hud(Id::Defaults, &catalog);
        assert!(picker.paused);
        assert_eq!(picker.overlay.section, Some(Id::Instruments));
        for id in switches {
            assert_eq!(
                picker.active(id),
                id.widget().initial_value == "true",
                "{id:?}"
            );
        }
    }

    #[test]
    fn scene_commands_dismiss_the_drawer_but_settings_stay_open() {
        let catalog = empty_catalog();
        let mut picker = Picker::default();
        for id in [
            Id::CycleCamera,
            Id::ResetCamera,
            Id::Map,
            Id::Timeline,
            Id::Pause,
            Id::Respawn,
        ] {
            picker.overlay.section = Some(Id::Settings);
            picker.hud(id, &catalog);
            assert_eq!(picker.overlay.section, None, "{id:?}");
        }
        picker.overlay.section = Some(Id::Settings);
        picker.hud(Id::Stats, &catalog);
        assert_eq!(picker.overlay.section, Some(Id::Settings));
    }

    #[test]
    fn hiding_a_nested_inspector_releases_picking_and_page_state() {
        let mut display = Display::default();
        display.toggle(Id::InspectPart);
        display.part_group = Some("hull");
        display.page = 2;
        display.toggle(Id::Back);
        assert_eq!(display.section, Some(Id::InspectPart));
        assert!(display.part_group.is_none());
        display.part_group = Some("hull");
        display.page = 2;
        display.toggle(Id::UiVisibility);
        assert!(display.hidden && display.section.is_none());
        assert!(display.part_group.is_none());
        assert_eq!(display.page, 0);
        display.toggle(Id::UiVisibility);
        assert!(!display.hidden && display.dock_closed);
        display.toggle(Id::Controls);
        assert_eq!(display.section, Some(Id::Controls));
        assert!(!display.dock_closed);
    }

    #[test]
    fn tabs_and_shortcuts_follow_the_modelica_layout() {
        assert_eq!(
            Id::Root.children(),
            [
                Id::Controls,
                Id::Players,
                Id::Instruments,
                Id::Settings,
                Id::Menu
            ]
        );
        assert_eq!(Id::key_binding("F7"), Some(Id::Pause));
        assert_eq!(Id::key_binding("KeyH"), Some(Id::Controls));
        assert_eq!(Id::key_binding("Home"), Some(Id::Respawn));
        assert_eq!(Id::key_binding("F8"), Some(Id::UiVisibility));
        assert_eq!(
            Id::Menu.children(),
            [Id::Pause, Id::Respawn, Id::Spawn, Id::MainMenu]
        );
        assert_eq!(Id::Npc.parent(), Some(Id::Players));
        assert_eq!(Id::Physics.parent(), Some(Id::Diagnostics));
        assert_eq!(Id::Diagnostics.parent(), Some(Id::Instruments));
        assert_eq!(Id::Radio.parent(), Some(Id::Instruments));
        assert!(Id::Instruments.children().contains(&Id::Timeline));
    }
}
