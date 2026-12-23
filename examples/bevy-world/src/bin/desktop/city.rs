use super::{
    assets::{Rig, native_glb},
    runner::{Control, Frame, Reply, Stream},
    terrain::Ground,
};
use bevy::{
    asset::AssetPlugin,
    core_pipeline::tonemapping::Tonemapping,
    ecs::system::SystemParam,
    gltf::GltfAssetLabel,
    input::mouse::{AccumulatedMouseMotion, AccumulatedMouseScroll},
    prelude::*,
    scene::SceneInstanceReady,
};
use rumoca_bevy_world::{
    CameraMode, CameraView, Presentation, Result as ViewerResult,
    hud::{ViewerAction, ViewerHud, ViewerHudPlugin},
};
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs, io,
    path::{Path, PathBuf},
    sync::Arc,
    time::{Duration, Instant},
};

#[derive(Deserialize)]
struct WorldManifest {
    scene: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct AnchorDefinition {
    body: Option<String>,
    mesh: Option<String>,
    #[serde(default)]
    forward_offset: f32,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ModelPresentation {
    #[serde(flatten)]
    views: Presentation,
    anchors: BTreeMap<String, AnchorDefinition>,
    hidden_visuals: Vec<String>,
}

#[derive(Resource)]
struct SceneSetup {
    _temporary_assets: tempfile::TempDir,
    mesh_path: PathBuf,
    rig: Rig,
    presentation: ModelPresentation,
}

struct Walking {
    stream: Stream,
    started: bool,
    paused: bool,
    frame: Option<Arc<Frame>>,
    timing: LoopTiming,
    /// Log average loop timings every report (`--timings`).
    log_timings: bool,
}

#[derive(Default)]
struct LoopTiming {
    start: Option<(Instant, f64)>,
    render_frames: u32,
    replies: u32,
    steps: u32,
    terrain: Duration,
    runner: Duration,
    apply: Duration,
}

#[derive(Resource)]
struct RigEntities {
    root: Entity,
    bodies: Vec<Entity>,
    anchors: BTreeMap<String, (usize, Transform)>,
    camera_index: usize,
}

#[derive(Component)]
struct Link;

#[derive(Component)]
struct ViewerCamera;

#[derive(Default, Resource)]
struct CityReady(bool);

const WINDOW: &str = "Rumoca Sim · City · AgiBot A3 Ultra";

impl SceneSetup {
    fn open(world: &Path, preview: &Path, presentation: &Path) -> ViewerResult<Self> {
        let city: WorldManifest = serde_json::from_slice(&fs::read(world.join("manifest.json"))?)?;
        let temporary = tempfile::tempdir()?;
        let path = world.join(city.scene);
        fs::write(
            temporary.path().join("City.glb"),
            native_glb(&fs::read(path)?)?,
        )?;
        let presentation: ModelPresentation = serde_json::from_slice(&fs::read(presentation)?)?;
        if presentation.views.version != 1 || presentation.views.cameras.is_empty() {
            return Err(io::Error::other("Expected a model presentation with camera views").into());
        }
        Ok(Self {
            _temporary_assets: temporary,
            mesh_path: preview.join("vendor/a3_ultra_p1d0"),
            rig: Rig::open(&preview.join("scene.json"))?,
            presentation,
        })
    }

    fn anchors(&self) -> ViewerResult<BTreeMap<String, (usize, Transform)>> {
        self.presentation
            .anchors
            .iter()
            .map(|(name, definition)| {
                let (body, mut pose) = if let Some(body) = &definition.body {
                    let index = self
                        .rig
                        .body_names
                        .iter()
                        .position(|candidate| candidate == body)
                        .ok_or_else(|| {
                            io::Error::other(format!("Camera anchor body {body} is missing"))
                        })?;
                    (index, Transform::IDENTITY)
                } else if let Some(visual) = definition
                    .mesh
                    .as_deref()
                    .and_then(|mesh| self.rig.visual(mesh))
                {
                    (visual.body - 1, visual.transform().with_scale(Vec3::ONE))
                } else {
                    return Err(io::Error::other(format!(
                        "Camera anchor {name} has no body or mesh"
                    ))
                    .into());
                };
                pose.translation += pose.rotation * Vec3::X * definition.forward_offset;
                Ok((name.clone(), (body, pose)))
            })
            .collect()
    }
}

pub fn launch(
    world: &Path,
    preview: &Path,
    presentation: &Path,
    executable: &Path,
    log_timings: bool,
) -> ViewerResult<()> {
    let scene = SceneSetup::open(world, preview, presentation)?;
    let asset_path = scene
        ._temporary_assets
        .path()
        .to_string_lossy()
        .into_owned();
    let walking = Walking {
        stream: Stream::new(executable, preview.join("sonic-policy"))?,
        started: false,
        paused: false,
        frame: None,
        timing: LoopTiming::default(),
        log_timings,
    };
    let exit = App::new()
        .insert_resource(scene)
        .insert_resource(ClearColor(Color::srgb(0.62, 0.77, 0.90)))
        .init_resource::<CityReady>()
        .insert_resource(ViewerHud::new(
            "AgiBot A3 Ultra",
            &[
                ViewerAction::Pause,
                ViewerAction::Camera,
                ViewerAction::Respawn,
            ],
        ))
        .add_plugins(ViewerHudPlugin)
        .insert_non_send_resource(walking)
        .add_plugins(
            DefaultPlugins
                .set(AssetPlugin {
                    file_path: asset_path,
                    ..default()
                })
                .set(WindowPlugin {
                    primary_window: Some(Window {
                        title: format!("{WINDOW} · Loading"),
                        resolution: (1280, 800).into(),
                        ..default()
                    }),
                    ..default()
                }),
        )
        .add_systems(Startup, spawn_scene)
        .add_systems(
            Update,
            (
                controls,
                index_ground,
                update_poses,
                update_camera,
                report_timing,
            )
                .chain(),
        )
        .run();
    if exit.is_success() {
        Ok(())
    } else {
        Err(io::Error::other("Bevy City stopped with an error").into())
    }
}

fn spawn_scene(
    mut commands: Commands,
    scene: Res<SceneSetup>,
    server: Res<AssetServer>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    mut exit: MessageWriter<AppExit>,
) {
    let result = scene.anchors().and_then(|anchors| {
        let parts = scene.rig.load_parts(
            &scene.mesh_path,
            &scene.presentation.hidden_visuals,
            &mut meshes,
            &mut materials,
        )?;
        let root = commands
            .spawn((
                Name::new("AgiBot A3 Ultra"),
                Visibility::Hidden,
                Transform::from_rotation(enu_basis()),
            ))
            .id();
        let bodies: Vec<_> = scene
            .rig
            .body_names
            .iter()
            .map(|name| {
                commands
                    .spawn((
                        Name::new(name.clone()),
                        Transform::IDENTITY,
                        Visibility::Inherited,
                        ChildOf(root),
                        Link,
                    ))
                    .id()
            })
            .collect();
        for part in parts {
            commands.spawn((
                Mesh3d(part.mesh),
                MeshMaterial3d(part.material),
                part.transform,
                ChildOf(bodies[part.body]),
            ));
        }
        commands.insert_resource(RigEntities {
            root,
            bodies,
            anchors,
            camera_index: 0,
        });
        Ok(())
    });
    if let Err(error) = result {
        fail(&mut exit, error);
        return;
    }
    commands
        .spawn(SceneRoot(
            server.load(GltfAssetLabel::Scene(0).from_asset("City.glb")),
        ))
        .observe(|_: On<SceneInstanceReady>, mut ready: ResMut<CityReady>| ready.0 = true);
    commands.insert_resource(GlobalAmbientLight {
        brightness: 750.0,
        ..default()
    });
    commands.spawn((
        DirectionalLight {
            shadows_enabled: true,
            illuminance: 15_000.0,
            ..default()
        },
        Transform::from_xyz(-5.0, 10.0, 6.0).looking_at(Vec3::ZERO, Vec3::Y),
    ));
    commands.spawn((Camera3d::default(), Tonemapping::AcesFitted, ViewerCamera));
}

fn enu_basis() -> Quat {
    Quat::from_rotation_x(-std::f32::consts::FRAC_PI_2)
}

fn fail(exit: &mut MessageWriter<AppExit>, error: Box<dyn std::error::Error>) {
    eprintln!("Rumoca City: {error}");
    exit.write(AppExit::error());
}

fn controls(
    keys: Res<ButtonInput<KeyCode>>,
    scene: Res<SceneSetup>,
    mut walking: NonSendMut<Walking>,
    mut entities: ResMut<RigEntities>,
    mut actions: MessageReader<ViewerAction>,
    mut exit: MessageWriter<AppExit>,
) {
    let mut pause = keys.just_pressed(KeyCode::Space);
    let mut respawn = keys.just_pressed(KeyCode::KeyR);
    for action in actions.read() {
        match action {
            ViewerAction::Pause => pause = true,
            ViewerAction::Respawn => respawn = true,
            ViewerAction::Camera => {
                entities.camera_index =
                    (entities.camera_index + 1) % scene.presentation.views.cameras.len();
            }
        }
    }
    if pause {
        walking.paused = !walking.paused;
        if let Err(error) = walking.stream.send(Control::Pause(walking.paused)) {
            fail(&mut exit, error);
        }
    }
    if respawn && let Err(error) = walking.stream.send(Control::Reset) {
        fail(&mut exit, error);
    }
    for key in keys.get_just_pressed() {
        let code = format!("{key:?}");
        let Some(action) = scene
            .presentation
            .views
            .actions
            .iter()
            .find(|action| action.keys.contains(&code))
        else {
            continue;
        };
        let motion = match action.id.as_str() {
            "cycleCamera" => {
                entities.camera_index =
                    (entities.camera_index + 1) % scene.presentation.views.cameras.len();
                continue;
            }
            "forward" => "forward",
            "backward" => "backward",
            "left" => "left",
            "right" => "right",
            _ => continue,
        };
        if let Err(error) = walking.stream.send(Control::Motion(motion)) {
            fail(&mut exit, error);
        }
    }
}

fn update_poses(
    mut walking: NonSendMut<Walking>,
    entities: Res<RigEntities>,
    mut links: Query<&mut Transform, With<Link>>,
    mut visibility: Query<&mut Visibility>,
    mut exit: MessageWriter<AppExit>,
) {
    let result = walking.stream.poll().and_then(|reply| {
        let Some(Reply {
            frame,
            steps,
            terrain_time,
            runner_time,
        }) = reply
        else {
            return Ok(());
        };
        let start = Instant::now();
        if walking
            .frame
            .as_ref()
            .is_none_or(|prior| prior.time > frame.time)
        {
            walking.timing = LoopTiming {
                start: Some((start, frame.time)),
                ..default()
            };
        }
        let poses = frame.transforms(entities.bodies.len())?;
        for (entity, pose) in entities.bodies.iter().zip(poses) {
            *links.get_mut(*entity)? = pose;
        }
        *visibility.get_mut(entities.root)? = Visibility::Inherited;
        let status = if frame.fallen {
            "Fell · R to respawn"
        } else {
            frame.motion.as_str()
        };
        if walking
            .frame
            .as_ref()
            .is_none_or(|prior| prior.motion != frame.motion || prior.fallen != frame.fallen)
        {
            info!(time = frame.time, motion = status, "AgiBot pose stream");
        }
        walking.timing.replies += 1;
        walking.timing.steps += steps;
        walking.timing.terrain += terrain_time;
        walking.timing.runner += runner_time;
        walking.timing.apply += start.elapsed();
        walking.frame = Some(frame);
        Ok(())
    });
    if let Err(error) = result {
        fail(&mut exit, error);
    }
}

fn walkable(name: &str) -> bool {
    name.starts_with("Central junction")
        || name.starts_with("Street approach")
        || name.starts_with("Block ") && name.contains(" paving")
}

fn index_ground(
    ready: Res<CityReady>,
    mut walking: NonSendMut<Walking>,
    rendered: Query<(Entity, &Mesh3d, &GlobalTransform)>,
    parents: Query<&ChildOf>,
    names: Query<&Name>,
    meshes: Res<Assets<Mesh>>,
    mut exit: MessageWriter<AppExit>,
) {
    if !ready.0 || walking.started {
        return;
    }
    let mut ground = Ground::default();
    for (entity, handle, world) in &rendered {
        let is_ground = std::iter::once(entity)
            .chain(parents.iter_ancestors(entity))
            .any(|ancestor| {
                names
                    .get(ancestor)
                    .is_ok_and(|name| walkable(name.as_str()))
            });
        if is_ground && let Some(mesh) = meshes.get(handle) {
            ground.insert_mesh(mesh, world);
        }
    }
    if let Err(error) = walking.stream.send(Control::Ground(ground)) {
        fail(&mut exit, error);
        return;
    }
    walking.started = true;
}

fn report_timing(
    mut walking: NonSendMut<Walking>,
    mut window: Single<&mut Window>,
    mut hud: ResMut<ViewerHud>,
) {
    let Some((start, initial_time)) = walking.timing.start else {
        return;
    };
    walking.timing.render_frames += 1;
    let wall = start.elapsed().as_secs_f64();
    if wall < 2.0 {
        return;
    }
    let Some(frame) = &walking.frame else { return };
    let time = frame.time;
    let status = if walking.paused {
        "Paused"
    } else if frame.fallen {
        "Fell · R to respawn"
    } else {
        frame.motion.as_str()
    };
    let frames = f64::from(walking.timing.render_frames) / wall;
    let realtime = (time - initial_time) / wall;
    hud.status(format!(
        "{status} · {frames:.0} FPS · {realtime:.2}× real time"
    ));
    window.title = format!(
        "{WINDOW} · {status} · {frames:.0} FPS · {realtime:.2}× realtime | WASD walk · V camera · R respawn"
    );
    if walking.log_timings {
        let timing = &walking.timing;
        info!(
            fps = frames,
            realtime,
            simulation_time = time,
            pose_updates_per_second = f64::from(timing.steps) / wall,
            terrain_ms = timing.terrain.as_secs_f64() * 1e3 / f64::from(timing.steps.max(1)),
            runner_ms = timing.runner.as_secs_f64() * 1e3 / f64::from(timing.steps.max(1)),
            apply_ms = timing.apply.as_secs_f64() * 1e3 / f64::from(timing.replies.max(1)),
            "City performance",
        );
    }
    walking.timing = LoopTiming {
        start: Some((Instant::now(), time)),
        ..default()
    };
}

fn view_anchor(
    name: &str,
    entities: &RigEntities,
    links: &Query<&Transform, With<Link>>,
) -> Option<Transform> {
    if name == "root" {
        return Some(Transform::IDENTITY);
    }
    let (body, local) = entities.anchors.get(name)?;
    let transform = links
        .get(entities.bodies[*body])
        .ok()?
        .mul_transform(*local);
    let basis = enu_basis();
    Some(
        Transform::from_translation(basis * transform.translation)
            .with_rotation(basis * transform.rotation * basis.inverse()),
    )
}

#[derive(SystemParam)]
struct OrbitInput<'w> {
    buttons: Res<'w, ButtonInput<MouseButton>>,
    motion: Res<'w, AccumulatedMouseMotion>,
    scroll: Res<'w, AccumulatedMouseScroll>,
}

fn update_camera(
    scene: Res<SceneSetup>,
    entities: Res<RigEntities>,
    links: Query<&Transform, With<Link>>,
    mut camera: Single<(&mut Transform, &mut Projection), (With<ViewerCamera>, Without<Link>)>,
    input: OrbitInput,
    mut views: Local<Vec<CameraView>>,
) {
    if views.is_empty() {
        *views = scene.presentation.views.cameras.clone();
    }
    let view = &mut views[entities.camera_index];
    if let Some(orbit) = view.orbit.as_mut() {
        if input.buttons.pressed(MouseButton::Left) {
            orbit.angle -= input.motion.delta.x * 0.008;
            orbit.tilt = (orbit.tilt + input.motion.delta.y * 0.006).clamp(0.04, 1.4);
        }
        orbit.distance = (orbit.distance * (-input.scroll.delta.y * 0.12).exp())
            .clamp(orbit.min_distance, orbit.max_distance);
    }
    let Some(anchor) = view_anchor(&view.anchor, &entities, &links) else {
        return;
    };
    let Some(frame) = view_anchor(&view.frame, &entities, &links) else {
        return;
    };
    if let Ok(transform) = view.transform(anchor, frame) {
        *camera.0 = transform;
    }
    if let Projection::Perspective(projection) = &mut *camera.1 {
        let fov = view.fov_degrees.to_radians();
        if fov != projection.fov {
            projection.fov = fov;
            projection.near = if matches!(view.mode, CameraMode::FirstPerson) {
                0.02
            } else {
                0.05
            };
        }
    }
}
