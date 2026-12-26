use crate::hud::{HudPanel, ViewerAction, ViewerHud, ViewerHudPlugin};
use crate::ocean_water::{OceanWaterMaterial, register_water};
use crate::{EntityPose, SimulationEntity, apply_frame, enu_vector};
use bevy::{
    asset::{AssetMetaCheck, AssetPlugin, LoadState, RecursiveDependencyLoadState},
    gltf::Gltf,
    light::{CascadeShadowConfigBuilder, DirectionalLightShadowMap, NotShadowCaster},
    prelude::*,
    render::{
        Render, RenderApp, RenderSystems, render_resource::PipelineCache, renderer::RenderQueue,
        view::Tonemapping,
    },
    window::WindowResolution,
    winit::{EventLoopProxy, EventLoopProxyWrapper, UpdateMode, WinitSettings, WinitUserEvent},
};
use serde::Deserialize;
use std::{
    cell::{Cell, RefCell},
    collections::BTreeMap,
    time::Duration,
};
use wasm_bindgen::prelude::*;

thread_local! {
    static VIEW: Cell<Option<[f32; 16]>> = const { Cell::new(None) };
    static ENTITIES: RefCell<Option<Vec<EntityPose>>> = const { RefCell::new(None) };
    static LINKS: RefCell<Option<Vec<EntityPose>>> = const { RefCell::new(None) };
    static LOADED: Cell<bool> = const { Cell::new(false) };
    static READY: Cell<bool> = const { Cell::new(false) };
    static PROGRESS: Cell<u32> = const { Cell::new(0) };
    static ERROR: RefCell<Option<String>> = const { RefCell::new(None) };
    static HUD_ENABLED: Cell<bool> = const { Cell::new(false) };
    static HUD_STATUS: RefCell<Option<String>> = const { RefCell::new(None) };
    static HUD_ACTIONS: Cell<u8> = const { Cell::new(0) };
    static RENDERED_FRAMES: Cell<u32> = const { Cell::new(0) };
    static EVENT_LOOP: RefCell<Option<EventLoopProxy<WinitUserEvent>>> = const { RefCell::new(None) };
    static REQUESTED_FRAME: Cell<u32> = const { Cell::new(0) };
    static FINISHED_FRAME: Cell<u32> = const { Cell::new(0) };
}

#[derive(Component)]
struct OceanCamera;

#[derive(Component)]
struct OceanSun;

#[derive(Component)]
struct OceanSurface;

#[derive(Resource)]
struct OceanAssets {
    files: BTreeMap<u32, Handle<Gltf>>,
    actor: Option<Handle<Gltf>>,
    scenes: Option<BTreeMap<u32, Vec<OceanPart>>>,
    links: Vec<Vec<OceanPart>>,
}

#[derive(Deserialize, Resource)]
struct OceanManifest {
    scene: String,
    meshes: BTreeMap<u32, String>,
    agibot: String,
}

#[derive(Clone)]
struct OceanPart {
    mesh: Mesh3d,
    material: MeshMaterial3d<StandardMaterial>,
    shadows: bool,
}

impl OceanPart {
    fn mount(&self, entity: &mut EntityCommands<'_>) {
        entity.insert((self.mesh.clone(), self.material.clone()));
        if !self.shadows {
            entity.insert(NotShadowCaster);
        }
    }
}

#[derive(Component)]
struct OceanMesh(u32);

#[derive(Resource, Default)]
struct OceanSnapshot {
    vessels: Vec<EntityPose>,
    actor: Vec<EntityPose>,
}

#[wasm_bindgen]
pub fn start_ocean(
    canvas: String,
    quality: u32,
    agibot: bool,
    manifest: &str,
) -> Result<(), JsError> {
    let manifest: OceanManifest = serde_json::from_str(manifest)?;
    let mut app = App::new();
    app.insert_resource(manifest);
    app.insert_resource(DirectionalLightShadowMap {
        size: if quality > 1 { 2048 } else { 1024 },
    });
    // The page asks for each frame (`ocean_draw`), because only it knows when the
    // GPU has room for one. The wait is finite because an endless one makes
    // Bevy's runner update without a pause.
    let on_request = UpdateMode::Reactive {
        wait: Duration::from_secs(3600),
        react_to_device_events: false,
        react_to_user_events: true,
        react_to_window_events: false,
    };
    app.insert_resource(WinitSettings {
        focused_mode: on_request,
        unfocused_mode: on_request,
    });
    app.add_plugins(
        DefaultPlugins
            .set(AssetPlugin {
                meta_check: AssetMetaCheck::Never,
                ..default()
            })
            .set(WindowPlugin {
                primary_window: Some(Window {
                    canvas: Some(canvas),
                    fit_canvas_to_parent: true,
                    prevent_default_event_handling: false,
                    resolution: WindowResolution::default().with_scale_factor_override(1.0),
                    ..default()
                }),
                ..default()
            }),
    );
    let event_loop = (**app.world().resource::<EventLoopProxyWrapper>()).clone();
    EVENT_LOOP.with(|proxy| *proxy.borrow_mut() = Some(event_loop));
    register_water(&mut app);
    app.add_plugins(ViewerHudPlugin)
        .insert_resource(ViewerHud::new(
            if agibot {
                "AgiBot A3 Ultra"
            } else {
                "Boston Whaler 190"
            },
            &[
                ViewerAction::Pause,
                ViewerAction::Camera,
                ViewerAction::Respawn,
            ],
        ))
        .insert_resource(ClearColor(Color::srgb(0.59, 0.73, 0.84)))
        .insert_resource(GlobalAmbientLight {
            color: Color::srgb(0.77, 0.89, 1.0),
            brightness: 320.0,
            ..default()
        })
        .insert_resource(OceanQuality(quality))
        .insert_resource(OceanActor(agibot))
        .init_resource::<OceanSnapshot>()
        .add_systems(Startup, mount)
        .add_systems(Update, update_hud)
        .add_systems(
            Update,
            (mount_harbor, update_view, update_entities, attach_models).chain(),
        );
    app.sub_app_mut(RenderApp).add_systems(
        Render,
        (acknowledge, report_finished).after(RenderSystems::Render),
    );
    app.run();
    Ok(())
}

#[derive(Resource)]
struct OceanQuality(u32);

#[derive(Resource)]
struct OceanActor(bool);

fn mount(
    mut commands: Commands,
    assets: Res<AssetServer>,
    manifest: Res<OceanManifest>,
    quality: Res<OceanQuality>,
    actor: Res<OceanActor>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut water: ResMut<Assets<OceanWaterMaterial>>,
) {
    commands.insert_resource(OceanAssets {
        files: manifest
            .meshes
            .iter()
            .map(|(&id, name)| (id, assets.load(format!("bevy-hud/ocean/{name}"))))
            .chain([(0, assets.load(format!("bevy-hud/ocean/{}", manifest.scene)))])
            .collect(),
        actor: actor
            .0
            .then(|| assets.load(format!("bevy-hud/ocean/{}", manifest.agibot))),
        scenes: None,
        links: Vec::new(),
    });
    commands.spawn((
        Camera3d::default(),
        Camera { ..default() },
        OceanCamera,
        Tonemapping::AcesFitted,
        if quality.0 > 1 {
            Msaa::Sample4
        } else {
            Msaa::Off
        },
        Transform::from_xyz(26.0, 34.0, 9.0).looking_at(Vec3::new(44.0, 2.0, -19.0), Vec3::Y),
    ));
    commands.spawn((
        OceanSun,
        DirectionalLight {
            illuminance: 6500.0,
            shadow_maps_enabled: true,
            ..default()
        },
        CascadeShadowConfigBuilder {
            num_cascades: 1,
            maximum_distance: 128.0,
            ..default()
        }
        .build(),
    ));
    commands.spawn((
        OceanSurface,
        NotShadowCaster,
        Mesh3d(meshes.add(Plane3d::new(Vec3::Y, Vec2::splat(2600.0)))),
        MeshMaterial3d(water.add(OceanWaterMaterial::new(
            Vec3::new(0.53, 0.82, -0.22),
            1.0,
            0.45,
            false,
        ))),
    ));
}

fn load_error(server: &AssetServer, file: &Handle<Gltf>) -> Option<String> {
    if let Some(LoadState::Failed(error)) = server.get_load_state(file.id()) {
        return Some(error.to_string());
    }
    if let Some(RecursiveDependencyLoadState::Failed(error)) =
        server.get_recursive_dependency_load_state(file.id())
    {
        return Some(error.to_string());
    }
    None
}

fn mount_harbor(
    mut commands: Commands,
    server: Res<AssetServer>,
    gltfs: Res<Assets<Gltf>>,
    scenes: Res<Assets<WorldAsset>>,
    mut assets: ResMut<OceanAssets>,
) {
    if assets.scenes.is_some() || ERROR.with(|error| error.borrow().is_some()) {
        return;
    }
    let files = || assets.files.values().chain(assets.actor.iter());
    if let Some(error) = files().find_map(|file| load_error(&server, file)) {
        ERROR.with(|status| *status.borrow_mut() = Some(error));
        return;
    }
    let loaded = files()
        .filter(|file| server.is_loaded_with_dependencies(*file))
        .count();
    PROGRESS.with(|progress| progress.set(loaded as u32));
    if loaded != files().count() {
        return;
    }
    let Some(geometry) = assets
        .files
        .iter()
        .map(|(&id, file)| {
            let scene = gltfs.get(file)?.default_scene.as_ref()?;
            Some((id, ocean_parts(scenes.get(scene)?)))
        })
        .collect::<Option<BTreeMap<_, _>>>()
    else {
        ERROR.with(|status| {
            *status.borrow_mut() = Some("A Bevy Ocean GLB is missing its default scene.".into())
        });
        return;
    };
    if geometry.values().any(Vec::is_empty) {
        ERROR.with(|status| {
            *status.borrow_mut() = Some("A Bevy Ocean GLB has no mesh primitives.".into())
        });
        return;
    }
    for part in &geometry[&0] {
        part.mount(&mut commands.spawn_empty());
    }
    assets.scenes = Some(geometry);
    if let Some(actor) = assets.actor.as_ref().and_then(|handle| gltfs.get(handle)) {
        assets.links = actor
            .scenes
            .iter()
            .map(|handle| scenes.get(handle).map(ocean_parts).unwrap_or_default())
            .collect();
    }
    LOADED.with(|loaded| loaded.set(true));
}

fn ocean_parts(scene: &WorldAsset) -> Vec<OceanPart> {
    // The bake stores geometry in the owning entity's frame, so each primitive
    // can be attached directly without cloning the glTF scene hierarchy.
    let Some(mut query) =
        QueryState::<(Entity, &Mesh3d, &MeshMaterial3d<StandardMaterial>)>::try_new(&scene.world)
    else {
        return Vec::new();
    };
    query
        .iter(&scene.world)
        .map(|(entity, mesh, material)| {
            let node_name = scene
                .world
                .get::<ChildOf>(entity)
                .and_then(|parent| scene.world.get::<Name>(parent.parent()));
            OceanPart {
                mesh: mesh.clone(),
                material: material.clone(),
                shadows: !node_name
                    .is_some_and(|name| name.as_str() == "Harbor surface without shadow"),
            }
        })
        .collect()
}

fn attach_models(
    mut commands: Commands,
    assets: Res<OceanAssets>,
    bodies: Query<(Entity, &SimulationEntity, Option<&OceanMesh>), Changed<SimulationEntity>>,
) {
    let Some(scenes) = &assets.scenes else {
        return;
    };
    for (entity, body, prior) in &bodies {
        let scene = if body.mesh >= 100 {
            assets.links.get(body.mesh as usize - 100)
        } else if body.mesh > 0 {
            scenes.get(&body.mesh)
        } else {
            None
        };
        if let Some(parts) = scene
            && prior.is_none_or(|model| model.0 != body.mesh)
        {
            commands
                .entity(entity)
                .despawn_children()
                .insert((OceanMesh(body.mesh), Visibility::Inherited))
                .with_children(|children| {
                    for part in parts {
                        part.mount(&mut children.spawn_empty());
                    }
                });
        }
    }
}

fn update_entities(world: &mut World) {
    if world.resource::<OceanAssets>().scenes.is_none() {
        return;
    }
    let vessels = ENTITIES.with(RefCell::take);
    let actor = LINKS.with(RefCell::take);
    if vessels.is_none() && actor.is_none() {
        return;
    }
    world.resource_scope(|world, mut snapshot: Mut<OceanSnapshot>| {
        if let Some(poses) = vessels {
            snapshot.vessels = poses;
        }
        if let Some(poses) = actor {
            snapshot.actor = poses;
        }
        let poses: Vec<_> = snapshot
            .vessels
            .iter()
            .chain(&snapshot.actor)
            .cloned()
            .collect();
        if let Err(error) = apply_frame(world, &poses) {
            ERROR.with(|message| *message.borrow_mut() = Some(error.to_string()));
        }
    });
}

type ViewCamera<'w, 's> = Single<
    'w,
    's,
    (&'static mut Transform, &'static mut Projection),
    (With<OceanCamera>, Without<OceanSun>, Without<OceanSurface>),
>;

fn update_view(
    mut camera: ViewCamera,
    mut sun: Single<
        (&mut Transform, &mut DirectionalLight),
        (With<OceanSun>, Without<OceanCamera>, Without<OceanSurface>),
    >,
    mut ocean: Single<
        (&mut Transform, &MeshMaterial3d<OceanWaterMaterial>),
        (With<OceanSurface>, Without<OceanSun>, Without<OceanCamera>),
    >,
    mut materials: ResMut<Assets<OceanWaterMaterial>>,
    mut ambient: ResMut<GlobalAmbientLight>,
    mut clear: ResMut<ClearColor>,
) {
    let Some(
        [
            e,
            n,
            u,
            look_e,
            look_n,
            look_u,
            east,
            north,
            up,
            _time,
            tide,
            sea_state,
            up_e,
            up_n,
            up_u,
            fov,
        ],
    ) = VIEW.with(|view| view.take())
    else {
        return;
    };
    let eye = enu_vector([e, n, u]);
    let camera_pose = Transform::from_translation(eye).looking_at(
        enu_vector([look_e, look_n, look_u]),
        enu_vector([up_e, up_n, up_u]),
    );
    if *camera.0 != camera_pose {
        *camera.0 = camera_pose;
    }
    if let Projection::Perspective(perspective) = &mut *camera.1 {
        let angle = fov.to_radians();
        if perspective.fov != angle {
            perspective.fov = angle;
        }
    }
    let direction = enu_vector([east, north, up]);
    let day = ((up + 0.055) / 0.29).clamp(0.0, 1.0);
    let warm = ((up + 0.03) / 0.35).clamp(0.0, 1.0);
    let light_dir = if up > -0.03 { direction } else { -direction };
    let sun_transform = Transform::from_translation(light_dir).looking_at(Vec3::ZERO, Vec3::Y);
    if *sun.0 != sun_transform {
        *sun.0 = sun_transform;
        sun.1.color = if up > -0.03 {
            Color::srgb(1.0, 0.47 + 0.48 * warm, 0.26 + 0.64 * warm)
        } else {
            Color::srgb(0.54, 0.68, 1.0)
        };
        sun.1.illuminance = 125.0 + 6900.0 * day;
        ambient.brightness = 29.0 + 280.0 * day;
        clear.0 = Color::srgb(0.035 + 0.56 * day, 0.065 + 0.66 * day, 0.14 + 0.71 * day);
    }
    let surface_center = Vec3::new(eye.x, tide, eye.z);
    if ocean.0.translation != surface_center {
        ocean.0.translation = surface_center;
    }
    let next = OceanWaterMaterial::new(direction, day, sea_state, false);
    if materials
        .get(&ocean.1.0)
        .is_some_and(|water| *water != next)
        && let Some(mut water) = materials.get_mut(&ocean.1.0)
    {
        *water = next;
    }
}

fn acknowledge(cache: Res<PipelineCache>) {
    let pending = cache.waiting_pipelines().count() as u32;
    if LOADED.with(Cell::get) && pending == 0 {
        READY.with(|ready| ready.set(true));
    }
    if READY.with(Cell::get) {
        RENDERED_FRAMES.with(|frames| frames.set(frames.get().wrapping_add(1)));
    }
}

/// Records when the GPU has finished the frame just submitted.
fn report_finished(queue: Res<RenderQueue>) {
    let frame = REQUESTED_FRAME.with(Cell::get);
    queue.on_submitted_work_done(move || FINISHED_FRAME.with(|finished| finished.set(frame)));
}

fn update_hud(
    mut hud: ResMut<ViewerHud>,
    mut panel: Single<&mut Visibility, With<HudPanel>>,
    mut actions: MessageReader<ViewerAction>,
) {
    let visibility = if HUD_ENABLED.with(Cell::get) {
        Visibility::Visible
    } else {
        Visibility::Hidden
    };
    if **panel != visibility {
        **panel = visibility;
    }
    if let Some(text) = HUD_STATUS.with(RefCell::take) {
        hud.status(text);
    }
    for action in actions.read() {
        let bit = match action {
            ViewerAction::Pause => 1,
            ViewerAction::Camera => 2,
            ViewerAction::Respawn => 4,
        };
        HUD_ACTIONS.with(|bits| bits.set(bits.get() | bit));
    }
}

#[wasm_bindgen]
pub fn ocean_hud(visible: bool, text: Option<String>) {
    HUD_ENABLED.with(|flag| flag.set(visible));
    HUD_STATUS.with(|next| *next.borrow_mut() = text);
}

#[wasm_bindgen]
pub fn ocean_hud_actions() -> u8 {
    HUD_ACTIONS.with(Cell::take)
}

/// Draws one frame and returns its number.
#[wasm_bindgen]
pub fn ocean_draw() -> Result<u32, JsError> {
    let frame = REQUESTED_FRAME.with(|requested| {
        requested.set(requested.get() + 1);
        requested.get()
    });
    EVENT_LOOP.with(|proxy| match &*proxy.borrow() {
        Some(event_loop) => Ok(event_loop.send_event(WinitUserEvent::WakeUp)?),
        None => Err(JsError::new("The Bevy Ocean app is not running.")),
    })?;
    Ok(frame)
}

/// The number of the last frame the GPU has finished.
#[wasm_bindgen]
pub fn ocean_finished_frame() -> u32 {
    FINISHED_FRAME.with(Cell::get)
}

#[wasm_bindgen]
pub fn ocean_rendered_frames() -> u32 {
    RENDERED_FRAMES.with(Cell::get)
}

#[wasm_bindgen]
pub fn ocean_view(values: &[f32]) {
    if let Ok(view) = values.try_into() {
        VIEW.with(|next| next.set(Some(view)));
    }
}

#[wasm_bindgen]
pub fn ocean_entities(rows: &[f64]) {
    let chunks = rows.chunks_exact(9);
    if !chunks.remainder().is_empty() {
        ERROR.with(|error| *error.borrow_mut() = Some("Incomplete ECS entity pose row".into()));
        return;
    }
    let poses: crate::Result<Vec<_>> = chunks
        .map(|row| EntityPose::from_enu_row(row[0], row[1], &row[2..]))
        .collect();
    match poses {
        Ok(poses) => ENTITIES.with(|entities| *entities.borrow_mut() = Some(poses)),
        Err(cause) => ERROR.with(|error| *error.borrow_mut() = Some(cause.to_string())),
    }
}

#[wasm_bindgen]
pub fn ocean_actor_links(positions: &[f32], rotations: &[f32], origin: &[f32], heading: f32) {
    let Ok(origin): Result<[f32; 3], _> = origin.try_into() else {
        return;
    };
    let heading = Quat::from_rotation_z(heading);
    let poses = positions
        .chunks_exact(3)
        .zip(rotations.chunks_exact(9))
        .enumerate()
        .map(|(index, (p, r))| {
            let matrix = Mat3::from_cols(
                Vec3::new(r[0], r[3], r[6]),
                Vec3::new(r[1], r[4], r[7]),
                Vec3::new(r[2], r[5], r[8]),
            );
            let rotation = heading * Quat::from_mat3(&matrix).normalize();
            let position = heading * Vec3::from_slice(p) + Vec3::from_array(origin);
            EntityPose {
                id: 100 + index as u32,
                mesh: 100 + index as u32,
                position: position.to_array().map(f64::from),
                quaternion: [rotation.w, rotation.x, rotation.y, rotation.z].map(f64::from),
            }
        })
        .collect();
    LINKS.with(|links| *links.borrow_mut() = Some(poses));
}

#[wasm_bindgen]
pub fn ocean_ready() -> bool {
    READY.with(Cell::get)
}

#[wasm_bindgen]
pub fn ocean_loaded_assets() -> u32 {
    PROGRESS.with(Cell::get)
}

#[wasm_bindgen]
pub fn ocean_error() -> Option<String> {
    ERROR.with(|error| error.borrow().clone())
}
