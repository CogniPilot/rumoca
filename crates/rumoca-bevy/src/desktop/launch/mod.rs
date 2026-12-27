mod atmosphere;
mod binding;
mod catalog;
mod check;
mod controls;
mod drawer;
mod instruments;
mod live;
mod lobby;
mod menu;
mod navigation;
mod options;
mod overlay;
mod pad;
mod placements;
mod preferences;
mod prepared;
mod rig;
mod session;
mod ui;
mod view;
mod walking;

use bevy::{asset::AssetPlugin, prelude::*, render::view::Tonemapping};
use catalog::Catalog;
use clap::Parser;
use rumoca_bevy::{
    Result,
    renderer::{ModelicaRenderPlugin, RenderMode, SimulationCamera},
};
use std::io;

#[derive(Clone, Copy, PartialEq, Eq, Default)]
enum Screen {
    #[default]
    Menu,
    Rooms,
    Worlds,
    Entities,
    Spawns,
    Editor,
    Running,
}

#[derive(Resource, Default)]
struct Picker {
    renderer: RenderMode,
    fleet: Option<u32>,
    world: usize,
    entity: usize,
    point: usize,
    screen: Screen,
    advanced: bool,
    shirt: usize,
    hair: usize,
    color: usize,
    skin: usize,
    paused: bool,
    overlay: overlay::Display,
}

#[derive(Component)]
struct Panel;

#[derive(Clone, Copy)]
enum Action {
    Renderer,
    Solo,
    Multiplayer,
    Join(u32),
    Open(Screen),
    Browse(&'static str),
    World(usize),
    Entity(usize),
    Point(usize),
    Advanced,
    Start,
    Back,
    Hair,
    Shirt,
    Color,
    Skin,
    Hud(rumoca_view::actions::Id),
    MapZoom(i8),
    MapFit,
    MapFollow,
    Bars,
    Hold,
    ControlPage(usize),
    Pin(rumoca_view::actions::Id),
    Relocate(usize),
}
impl Picker {
    fn apply(&mut self, action: Action, catalog: &Catalog) {
        use Screen::*;
        match action {
            Action::Renderer => self.renderer = menu::next_renderer(self.renderer),
            Action::Solo => {
                self.fleet = None;
                self.screen = Menu;
            }
            Action::Multiplayer => lobby::select(self, catalog),
            Action::Join(fleet) => {
                self.fleet = Some(fleet);
                self.screen = Menu;
            }
            Action::Browse(href) => menu::browse(&catalog.host.web_url, href),
            Action::World(index) => {
                self.world = index;
                self.point = 0;
                self.screen = Menu;
            }
            Action::Point(index) => {
                self.point = index;
                self.screen = Menu;
            }
            Action::Entity(index) => {
                self.entity = index;
                self.screen = Menu;
            }
            Action::Open(page) => self.screen = page,
            Action::Advanced => self.advanced = !self.advanced,
            Action::Back => {
                self.screen = Menu;
                self.paused = false;
                self.overlay.leave();
            }
            Action::Start => {
                self.screen = if catalog.entities[self.entity].id == "Actor" && self.screen == Menu
                {
                    Editor
                } else {
                    Running
                }
            }
            Action::Shirt => self.shirt = 1 - self.shirt,
            Action::Hair => self.hair = (self.hair + 1) % 7,
            Action::Color => self.color = (self.color + 1) % 5,
            Action::Skin => self.skin = (self.skin + 1) % 3,
            Action::Hud(id) => self.hud(id, catalog),
            Action::MapZoom(by) => self.overlay.chart.zoom(by),
            Action::MapFollow => self.overlay.chart = rumoca_view::chart::View::track(),
            Action::MapFit => self.overlay.chart = default(),
            Action::Bars => {
                self.overlay.window.bars_ms =
                    rumoca_view::timing::Window::next(self.overlay.window.bars_ms)
            }
            Action::Hold => {
                self.overlay.window.hold_ms =
                    rumoca_view::timing::Window::next(self.overlay.window.hold_ms)
            }
            Action::ControlPage(page) => self.overlay.page = page,
            Action::Pin(id) => self.overlay.preferences.switch_pin(id),
            Action::Relocate(point) => {
                self.point = point;
                self.overlay.section = None;
                self.overlay.reset += 1;
                self.overlay.reset_view();
            }
        }
        if self.fleet.is_some() && lobby::supported(self, catalog).is_none() {
            self.fleet = None;
        }
    }
}
fn keyboard(keys: Res<ButtonInput<KeyCode>>, mut picker: ResMut<Picker>, catalog: Res<Catalog>) {
    use bevy::reflect::enums::Enum;
    use rumoca_view::actions::Id;
    for &key in keys.get_just_pressed() {
        if let Some(id) = Id::key_binding(key.variant_name()) {
            if id == Id::Respawn
                && (keys.pressed(KeyCode::ShiftLeft) || keys.pressed(KeyCode::ShiftRight))
            {
                continue;
            }
            if picker.screen == Screen::Running
                && id == Id::MainMenu
                && picker.overlay.section.is_some()
            {
                picker.apply(Action::Hud(Id::Back), &catalog);
            } else if picker.screen == Screen::Running {
                picker.apply(Action::Hud(id), &catalog);
            } else if id == Id::MainMenu {
                picker.apply(Action::Back, &catalog);
            } else if id == Id::Renderer {
                picker.apply(Action::Renderer, &catalog);
            }
        }
    }
    if menu::start_pressed(&keys) && matches!(picker.screen, Screen::Menu | Screen::Editor) {
        picker.apply(Action::Start, &catalog)
    }
}
fn index(items: &[catalog::Item], id: &str) -> Result<usize> {
    let norm = |s: &str| s.to_lowercase().replace(['-', ' '], "");
    items
        .iter()
        .position(|i| norm(&i.id) == norm(id) || norm(&i.name) == norm(id))
        .ok_or_else(|| io::Error::other(format!("Unknown model {id}")).into())
}
fn select_renderer(
    mut picker: ResMut<Picker>,
    mut mode: ResMut<RenderMode>,
    mut last: Local<RenderMode>,
) {
    if picker.screen == Screen::Running && *last == picker.renderer && *mode != *last {
        picker.renderer = *mode;
    }
    let chosen = if picker.screen == Screen::Running {
        picker.renderer
    } else {
        RenderMode::Bevy
    };
    mode.set_if_neq(chosen);
    *last = chosen;
}
pub fn city(
    world: &std::path::Path,
    preview: &std::path::Path,
    presentation: &std::path::Path,
    runner: &std::path::Path,
    timings: bool,
) -> Result<()> {
    let rig = rig::Setup {
        preview: preview.into(),
        presentation: presentation.into(),
        executable: Some(runner.into()),
        timings,
    };
    open(
        &[
            "--world".into(),
            "City".into(),
            "--entity".into(),
            "AgibotA3Ultra".into(),
        ],
        Some((world, rig)),
    )
}

pub fn run(args: &[String]) -> Result<()> {
    open(args, None)
}

fn open(args: &[String], city: Option<(&std::path::Path, rig::Setup)>) -> Result<()> {
    let options = options::Options::parse_from(
        std::iter::once("rumoca-bevy").chain(args.iter().map(String::as_str)),
    );
    let dir = tempfile::tempdir()?;
    let mut catalog = Catalog::load(&options.host, dir.path())?;
    if let Some((world, rig)) = city {
        catalog.override_city(dir.path(), world, rig)?;
    }
    let mut picker = options.picker(&catalog)?;
    if let Some(folder) = &options.prepare_session {
        return prepared::prepare(&catalog, &picker, folder);
    }
    if let Some(folder) = &options.prepare_catalog {
        let placements =
            catalog.placements(&picker, options.world.is_some(), options.spawn.is_some());
        return prepared::catalog_sessions(&catalog, &placements, folder);
    }
    let out = options.check_placements;
    let mut app = App::new();
    let verifying = out.is_some();
    if !verifying {
        picker.overlay.preferences = preferences::Preferences::load();
    }
    let mut resolution = (1180, 760);
    if let Some(out) = out {
        let check = check::Check::new(
            out,
            &mut catalog,
            options.world.is_some(),
            options.spawn.is_some(),
            &mut picker,
        )?;
        app.insert_resource(check)
            .add_systems(First, check::advance)
            .add_systems(Update, check::capture.after(rig::camera));
        resolution = (480, 300);
    }
    app.insert_resource(picker)
        .insert_resource(catalog)
        .insert_resource(ClearColor(ui::BASE))
        .insert_resource(GlobalAmbientLight {
            brightness: 980.,
            ..default()
        })
        .add_plugins(
            DefaultPlugins
                .set(bevy::render::RenderPlugin {
                    synchronous_pipeline_compilation: verifying,
                    ..default()
                })
                .set(AssetPlugin {
                    file_path: dir.path().display().to_string(),
                    ..default()
                })
                .set(WindowPlugin {
                    primary_window: Some(Window {
                        title: "Rumoca Sim".into(),
                        resolution: resolution.into(),
                        ..default()
                    }),
                    ..default()
                }),
        )
        .add_plugins(ModelicaRenderPlugin);
    rumoca_bevy::ocean_water::register_water(&mut app);
    let result = app
        .init_resource::<lobby::Online>()
        .init_resource::<lobby::Browser>()
        .init_resource::<live::Runtime>()
        .init_resource::<view::Look>()
        .init_resource::<pad::Pad>()
        .init_resource::<instruments::Meter>()
        .init_resource::<instruments::Offset>()
        .add_systems(First, instruments::meter::begin)
        .add_systems(
            PreUpdate,
            instruments::meter::inputs.after(bevy::input::InputSystems),
        )
        .add_systems(Last, instruments::meter::finish)
        .add_systems(
            PostUpdate,
            (
                instruments::refresh,
                instruments::position,
                instruments::bars::paint,
                instruments::bars::update,
                navigation::update,
                atmosphere::axes,
                atmosphere::update,
                preferences::persist.run_if(not(resource_exists::<check::Check>)),
            ),
        )
        .add_systems(
            Startup,
            |mut commands: Commands, mut fonts: ResMut<Assets<Font>>| {
                let font = Font::from_bytes(rumoca_view::UI_FONT.to_vec());
                fonts
                    .insert(AssetId::default(), font)
                    .expect("default UI font");
                commands.spawn((
                    SimulationCamera,
                    Camera3d::default(),
                    Tonemapping::AcesFitted,
                ));
                commands.spawn((
                    DirectionalLight {
                        illuminance: 6400.,
                        shadow_maps_enabled: true,
                        ..default()
                    },
                    Transform::from_xyz(5., 8., 4.).looking_at(Vec3::ZERO, Vec3::Y),
                ));
            },
        )
        .add_systems(
            Update,
            (
                keyboard.run_if(not(resource_exists::<check::Check>)),
                select_renderer,
                lobby::discover,
                ui::refresh.run_if(not(resource_exists::<check::Check>)),
                ui::hover,
                view::spawn,
                view::sync_water,
                live::bind_links,
                pad::release,
                live::drive.run_if(not(resource_exists::<check::Check>)),
                pad::finish,
                lobby::play.run_if(not(resource_exists::<check::Check>)),
                live::move_links,
                view::wardrobe,
                view::navigate,
                view::stream_tiles,
                rig::animate,
                rig::camera,
            )
                .chain(),
        )
        .run();
    if !result.is_success() {
        return Err(io::Error::other("Simulator check or session failed").into());
    }
    Ok(())
}
