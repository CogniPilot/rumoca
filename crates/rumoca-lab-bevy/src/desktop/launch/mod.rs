mod atmosphere;
mod beams;
mod benchmark;
mod binding;
mod catalog;
mod check;
mod cockpit;
mod combat;
mod controller;
mod controls;
mod dashboard;
mod deformation;
mod drawer;
mod fidelity;
mod ground_lights;
mod hardware;
mod hinges;
mod inspection;
mod instances;
mod instruments;
mod live;
mod lobby;
mod menu;
mod navigation;
mod options;
mod overlay;
mod pad;
mod paths;
mod placements;
mod planet;
mod preferences;
mod prepared;
mod ready;
mod rig;
mod session;
mod skin;
mod sound;
mod teams;
mod transmitter;
mod tuning;
mod ui;
mod view;
mod volumes;
mod walking;
mod weather;

use bevy::{
    asset::AssetPlugin,
    prelude::*,
    render::view::Tonemapping,
    window::{MonitorSelection, WindowMode},
};
use catalog::Catalog;
use clap::Parser;
use rumoca_lab_bevy::{
    Result,
    renderer::{ModelicaRenderPlugin, RenderMode, SimulationCamera},
};
use std::io;

#[derive(Clone, Copy, PartialEq, Eq, Default)]
enum Screen {
    #[default]
    Menu,
    Hardware,
    Tuning,
    Preparing,
    Rooms,
    Worlds,
    Entities,
    Spawns,
    Editor,
    Running,
}

#[derive(Resource, Default)]
struct Picker {
    fidelity: usize,
    formation: Option<teams::Mode>,
    npc_fidelity: Vec<String>,
    unarmed: bool,
    renderer: RenderMode,
    reduced_motion: bool,
    fleet: Option<u32>,
    world: usize,
    entity: usize,
    point: usize,
    explicit_point: bool,
    screen: Screen,
    advanced: bool,
    shirt: usize,
    hair: usize,
    color: usize,
    skin: usize,
    paused: bool,
    controller: bool,
    overlay: overlay::Display,
    hardware: hardware::Setup,
    tuning: tuning::Tuning,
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
    Hardware(hardware::Command),
    Tune(tuning::Command),
    Browse(&'static str),
    World(usize),
    Entity(usize),
    Point(usize),
    Advanced,
    Start,
    Contest(teams::Mode),
    Back,
    Hair,
    Shirt,
    Color,
    Skin,
    Hud(rumoca_lab::actions::Id),
    MapZoom(i8),
    MapFit,
    MapFollow,
    MapSpawns,
    MapTool(usize),
    MapCompact,
    Bars,
    Hold,
    ControlPage(usize),
    InspectGroup(&'static str),
    Inspect(Option<(&'static str, usize)>),
    ControlBank(&'static str),
    Pin(rumoca_lab::actions::Id),
    Relocate(usize),
}
impl Picker {
    fn apply(&mut self, action: Action, catalog: &Catalog) {
        use Screen::*;
        if self.tuning.active() {
            if matches!(
                action,
                Action::Back
                    | Action::Hud(rumoca_lab::actions::Id::MainMenu)
                    | Action::Tune(tuning::Command::Cancel)
            ) {
                self.tune(tuning::Command::Cancel, catalog);
            }
            return;
        }
        if matches!(
            action,
            Action::World(_) | Action::Entity(_) | Action::Point(_) | Action::Join(_)
        ) {
            self.fidelity = 0;
        }
        if matches!(
            action,
            Action::World(_)
                | Action::Entity(_)
                | Action::Point(_)
                | Action::Join(_)
                | Action::Solo
                | Action::Start
                | Action::Back
        ) {
            self.leave_match();
        }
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
                self.explicit_point = false;
                self.point =
                    catalog.worlds[index].preferred_point(&catalog.entities[self.entity], None);
                self.screen = Menu;
            }
            Action::Point(index) => {
                self.point = index;
                self.explicit_point = true;
                self.screen = Menu;
            }
            Action::Entity(index) => {
                self.entity = index;
                self.point = catalog.worlds[self.world].preferred_point(
                    &catalog.entities[index],
                    self.explicit_point.then_some(self.point),
                );
                self.screen = Menu;
            }
            Action::Open(page) => {
                self.tuning.selecting =
                    self.screen == Tuning && matches!(page, Worlds | Entities | Spawns);
                self.screen = page;
                if page == Hardware {
                    self.hardware.open();
                }
            }
            Action::Hardware(command) => self.hardware.apply(command),
            Action::Tune(command) => self.tune(command, catalog),
            Action::Advanced => self.advanced = !self.advanced,
            Action::Back => {
                self.screen = Menu;
                self.paused = false;
                self.overlay.leave();
            }
            Action::Contest(mode) => {
                if let Err(error) = self.choose_match(catalog, mode, None) {
                    warn!("{error}");
                } else {
                    self.explicit_point = false;
                }
            }
            Action::Start => {
                self.screen = if self.screen == Menu && catalog.entities[self.entity].opens_editor()
                {
                    Editor
                } else {
                    Running
                }
            }
            Action::Shirt => self.shirt = (self.shirt + 1) % menu::wardrobe::SHIRTS.len(),
            Action::Hair => self.hair = (self.hair + 1) % menu::wardrobe::HAIR_MESHES.len(),
            Action::Color => self.color = (self.color + 1) % menu::wardrobe::SHIRT_COLORS.len(),
            Action::Skin => self.skin = (self.skin + 1) % menu::wardrobe::SKIN_COLORS.len(),
            Action::Hud(id) => self.hud(id, catalog),
            Action::MapZoom(by) => self.overlay.chart.zoom(by),
            Action::MapFollow => self.overlay.chart = rumoca_lab::chart::View::track(),
            Action::MapCompact => {
                self.overlay.map_compact ^= true;
                self.overlay.map_tool = 0;
            }
            Action::MapTool(tool) => {
                self.overlay.map_tool = if self.overlay.map_tool == tool {
                    0
                } else {
                    tool
                };
            }
            Action::MapSpawns => self.overlay.show_spawns ^= true,
            Action::MapFit => self.overlay.chart = default(),
            Action::Bars => {
                self.overlay.window.bars_ms =
                    rumoca_lab::timing::Window::next(self.overlay.window.bars_ms)
            }
            Action::Hold => {
                self.overlay.window.hold_ms =
                    rumoca_lab::timing::Window::next(self.overlay.window.hold_ms)
            }
            Action::ControlPage(page) => self.overlay.page = page,
            Action::InspectGroup(group) => {
                self.overlay.part_group = Some(group);
                self.overlay.page = 0;
            }
            Action::Inspect(item) => {
                if let Some(panel) = catalog.entities[self.entity].panel.as_ref() {
                    self.overlay.inspect(panel, item);
                }
            }
            Action::ControlBank(name) => {
                self.overlay.bank = name;
                self.overlay.page = 0;
            }
            Action::Pin(id) => self.overlay.preferences.switch_pin(id),
            Action::Relocate(point) => self.relocate(point, catalog),
        }
        if self.screen == Menu && self.tuning.selecting {
            self.tuning.selecting = false;
            self.screen = Tuning;
        }
        if matches!(action, Action::Start | Action::Contest(_)) {
            self.optimize_launch(catalog);
        }
        if self.fleet.is_some() && lobby::supported(self, catalog).is_none() {
            self.fleet = None;
        }
    }
}
fn window_mode(fullscreen: bool, monitor: MonitorSelection) -> WindowMode {
    if fullscreen {
        WindowMode::BorderlessFullscreen(monitor)
    } else {
        WindowMode::Windowed
    }
}

fn fullscreen(mut window: Single<&mut Window, With<bevy::window::PrimaryWindow>>) {
    if window.focused {
        window.mode = window_mode(
            window.mode == WindowMode::Windowed,
            MonitorSelection::Current,
        );
    }
}

fn keyboard(keys: Res<ButtonInput<KeyCode>>, mut picker: ResMut<Picker>, catalog: Res<Catalog>) {
    use bevy::reflect::enums::Enum;
    use rumoca_lab::actions::Id;
    let shift = keys.pressed(KeyCode::ShiftLeft) || keys.pressed(KeyCode::ShiftRight);
    for &key in keys.get_just_pressed() {
        if let Some(id) = Id::key_binding(key.variant_name()) {
            if id == Id::Respawn && shift {
                continue;
            }
            if picker.screen == Screen::Running {
                let command = picker
                    .overlay
                    .section
                    .and(id.widget().drawer_key)
                    .unwrap_or(id);
                if command == Id::CycleCamera && shift {
                    picker.cycle_camera(&catalog, -1.);
                    picker.overlay.section = None;
                } else {
                    picker.apply(Action::Hud(command), &catalog);
                }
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
    let boot = std::time::Instant::now();
    let options = options::Options::parse_from(
        std::iter::once("rumoca-lab-bevy").chain(args.iter().map(String::as_str)),
    );
    if let Some(result) = options.check_survey() {
        return result;
    }
    let dir = tempfile::tempdir()?;
    let mut catalog = Catalog::load(&options.host, dir.path())?;
    if let Some((world, rig)) = city {
        catalog.override_city(world, rig)?;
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
    app.insert_resource(view::activity::clock::Clock::open(
        options.traffic_host,
        options.traffic_follow.as_deref(),
        &catalog,
        picker.world,
    )?);
    let verifying = out.is_some();
    options.benchmark.configure(&mut app, &mut picker, boot)?;
    if !verifying && options.benchmark.seconds.is_none() {
        picker.overlay.preferences = preferences::Preferences::load();
    }
    if let Some(path) = options.weather_file.as_deref() {
        app.insert_resource(weather::Pinned::load(path)?);
        picker.overlay.preferences.use_forecast_clock();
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
    catalog.register_sources(&mut app, dir.path());
    app.insert_resource(picker)
        .insert_resource(catalog)
        .insert_resource(ClearColor(ui::BASE))
        .insert_resource(GlobalAmbientLight {
            brightness: 980.,
            ..default()
        })
        .add_plugins(
            DefaultPlugins
                .set(rumoca_lab_bevy::renderer::scenery_gltf())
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
                        title: "Rumoca Lab".into(),
                        resolution: resolution.into(),
                        mode: window_mode(options.fullscreen, MonitorSelection::Primary),
                        present_mode: if options.benchmark.uncapped {
                            bevy::window::PresentMode::AutoNoVsync
                        } else {
                            default()
                        },
                        ..default()
                    }),
                    ..default()
                }),
        )
        .add_plugins(ModelicaRenderPlugin);
    ready::register(&mut app);
    view::turf::register(&mut app);
    options.benchmark.diagnostics(&mut app);
    rumoca_lab_bevy::ocean_water::register_water(&mut app);
    planet::register(&mut app);
    beams::register(&mut app);
    cockpit::register(&mut app);
    combat::register(&mut app);
    hardware::register(&mut app);
    let result = app
        .init_resource::<lobby::Online>()
        .init_resource::<lobby::Browser>()
        .init_resource::<live::Runtime>()
        .init_resource::<view::Look>()
        .init_resource::<pad::Pad>()
        .init_non_send::<controller::Device>()
        .add_systems(
            PreUpdate,
            controller::poll.run_if(not(resource_exists::<check::Check>)),
        )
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
                preferences::persist
                    .run_if(not(resource_exists::<check::Check>))
                    .run_if(not(resource_exists::<benchmark::Benchmark>)),
            ),
        )
        .add_systems(
            Startup,
            |mut commands: Commands, mut fonts: ResMut<Assets<Font>>| {
                let font = Font::from_bytes(rumoca_lab::UI_FONT.to_vec());
                fonts
                    .insert(AssetId::default(), font)
                    .expect("default UI font");
                commands.spawn((
                    SimulationCamera,
                    Camera3d::default(),
                    // Many small dynamic meshes make GPU batch and bind preparation
                    // more expensive than encoding the visible draws directly.
                    bevy::render::view::NoIndirectDrawing,
                    bevy::core_pipeline::prepass::DepthPrepass,
                    Tonemapping::AcesFitted,
                ));
                commands.spawn((
                    DirectionalLight {
                        illuminance: 6400.,
                        shadow_maps_enabled: true,
                        ..default()
                    },
                    atmosphere::sun_cascades(),
                    Transform::from_xyz(5., 8., 4.).looking_at(Vec3::ZERO, Vec3::Y),
                ));
            },
        )
        .add_systems(
            Update,
            (
                fullscreen.run_if(bevy::input::common_conditions::input_just_pressed(
                    KeyCode::F11,
                )),
                keyboard.run_if(not(resource_exists::<check::Check>)),
                select_renderer,
                lobby::discover,
                ui::refresh.run_if(not(resource_exists::<check::Check>)),
                ui::hover,
                view::spawn,
                live::bind_links,
                pad::release,
                transmitter::sample,
                live::drive.run_if(not(resource_exists::<check::Check>)),
                view::sync_water,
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
        .add_systems(
            Update,
            (hinges::bind, hinges::pose).chain().after(live::move_links),
        )
        .add_systems(Update, view::tiles::fade.after(view::stream_tiles))
        .add_systems(
            Update,
            tuning::progress.after(keyboard).before(select_renderer),
        )
        .add_systems(Update, skin::apply.after(ui::refresh).before(ui::hover))
        .add_systems(Update, weather::update.after(rig::camera))
        .add_observer(view::activity::bind)
        .add_systems(
            Update,
            (view::activity::clock::sync, view::activity::update)
                .chain()
                .after(weather::update),
        )
        .add_systems(
            PostUpdate,
            view::activity::parked_detail
                .after(rumoca_lab_bevy::renderer::ScenerySync)
                .before(bevy::camera::visibility::VisibilitySystems::VisibilityPropagate),
        )
        .add_systems(
            Update,
            (instances::update, paths::update).after(live::drive),
        )
        .add_systems(
            PostUpdate,
            inspection::update.after(TransformSystems::Propagate),
        )
        .add_systems(
            Update,
            (
                deformation::bind,
                deformation::move_pins,
                paths::bind_fallbacks,
                paths::move_fallbacks,
            )
                .chain()
                .after(live::move_links),
        )
        .add_systems(
            PostUpdate,
            deformation::deform
                .after(TransformSystems::Propagate)
                .before(rumoca_lab_bevy::renderer::MaterialSync),
        )
        .add_systems(Update, dashboard::sample.after(live::drive))
        .add_systems(Update, sound::listen.after(weather::update))
        .run();
    if !result.is_success() {
        return Err(io::Error::other("Simulator check or session failed").into());
    }
    Ok(())
}
