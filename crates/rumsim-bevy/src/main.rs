use bevy::{
    input::mouse::{AccumulatedMouseMotion, AccumulatedMouseScroll},
    prelude::*,
    render::view::Tonemapping,
};
use rumsim_bevy::renderer;
use rumsim_bevy::{EntityPose, Result, SimulationEntity, apply_frame, fmu::Simulation};
use std::{io, path::Path};

#[path = "desktop/assets.rs"]
mod assets;
#[path = "desktop/instances.rs"]
mod instances;
#[path = "desktop/launch/mod.rs"]
mod launch;
#[path = "desktop/runner.rs"]
mod runner;
#[path = "desktop/terrain.rs"]
mod terrain;

use rumsim_bevy::hud::{ViewerAction, ViewerHud, ViewerHudPlugin};

const STEP: f64 = 0.02;

struct Driver {
    simulation: Simulation,
    input: Option<(String, f64)>,
    paused: bool,
}

#[derive(Default, Resource)]
struct Snapshot {
    time: Option<f64>,
    poses: Vec<EntityPose>,
}

#[derive(Resource)]
struct Marker {
    shape: Handle<Mesh>,
    material: Handle<StandardMaterial>,
}

#[derive(Component)]
struct OrbitCamera {
    yaw: f32,
    tilt: f32,
    distance: f32,
}

fn main() -> Result<()> {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    if let [mode, world, preview, presentation, executable, flags @ ..] = args.as_slice()
        && mode == "--city"
        && (flags.is_empty() || flags == ["--timings"])
    {
        return launch::city(
            Path::new(world),
            Path::new(preview),
            Path::new(presentation),
            Path::new(executable),
            !flags.is_empty(),
        );
    }
    if args.first().is_none_or(|s| s.starts_with('-')) {
        return launch::run(&args);
    }
    let (path, input) = match args.as_slice() {
        [path] => (path, None),
        [path, input, speed] => (path, Some((input.clone(), speed.parse::<f64>()?))),
        _ => {
            return Err(io::Error::other(
                "Use rumsim WORLD.fmu [REAL_INPUT SPEED] or rumsim --help",
            )
            .into());
        }
    };
    let mut simulation = Simulation::open(Path::new(path))?;
    if let Some((name, speed)) = &input {
        if !speed.is_finite() || *speed <= 0.0 {
            return Err(io::Error::other("Input speed must be positive and finite").into());
        }
        simulation.set_real_input(name, 0.0)?;
    }
    App::new()
        .insert_non_send(Driver {
            simulation,
            input,
            paused: false,
        })
        .init_resource::<Snapshot>()
        .insert_resource(ViewerHud::new("Rumoca Sim", &[ViewerAction::Pause]))
        .add_plugins(ViewerHudPlugin)
        .insert_resource(Time::<Fixed>::from_seconds(STEP))
        .insert_resource(ClearColor(Color::srgb(0.06, 0.10, 0.14)))
        .add_plugins(DefaultPlugins.set(WindowPlugin {
            primary_window: Some(Window {
                title: "Rumoca Sim | W/S move · Drag orbit · Scroll zoom · P pause".into(),
                resolution: (1120, 720).into(),
                ..default()
            }),
            ..default()
        }))
        .add_systems(Startup, scene)
        .add_systems(FixedUpdate, step)
        .add_systems(
            Update,
            (pause, sample, publish, attach_markers, orbit).chain(),
        )
        .run();
    Ok(())
}

fn scene(
    mut commands: Commands,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    commands.insert_resource(Marker {
        shape: meshes.add(Cuboid::new(0.42, 0.42, 0.42)),
        material: materials.add(Color::srgb(0.20, 0.75, 0.68)),
    });
    commands.spawn((
        Mesh3d(meshes.add(Cuboid::new(200.0, 0.1, 200.0))),
        MeshMaterial3d(materials.add(Color::srgb(0.18, 0.22, 0.27))),
        Transform::from_xyz(0.0, 1.72, -1.0),
    ));

    let line = meshes.add(Cuboid::new(40.0, 0.005, 0.014));
    let paint = materials.add(Color::srgb(0.29, 0.37, 0.44));
    for meter in -20..=20 {
        commands.spawn((
            Mesh3d(line.clone()),
            MeshMaterial3d(paint.clone()),
            Transform::from_xyz(0.0, 1.774, meter as f32),
        ));
        commands.spawn((
            Mesh3d(line.clone()),
            MeshMaterial3d(paint.clone()),
            Transform::from_xyz(meter as f32, 1.774, 0.0)
                .with_rotation(Quat::from_rotation_y(std::f32::consts::FRAC_PI_2)),
        ));
    }
    commands.spawn((
        DirectionalLight {
            shadow_maps_enabled: true,
            illuminance: 14_000.0,
            ..default()
        },
        Transform::from_xyz(-3.0, 8.0, 2.0).looking_at(Vec3::ZERO, Vec3::Y),
    ));
    commands.spawn((
        Camera3d::default(),
        Tonemapping::AcesFitted,
        OrbitCamera {
            yaw: 0.52,
            tilt: 0.46,
            distance: 6.8,
        },
    ));
}

fn fail(mut exit: MessageWriter<'_, AppExit>, error: Box<dyn std::error::Error>) {
    eprintln!("Rumoca world: {error}");
    exit.write(AppExit::error());
}

fn pause(
    mut driver: NonSendMut<Driver>,
    keys: Res<ButtonInput<KeyCode>>,
    mut actions: MessageReader<ViewerAction>,
    mut hud: ResMut<ViewerHud>,
) {
    let clicked = actions.read().any(|action| *action == ViewerAction::Pause);
    if clicked || ViewerAction::Pause.just_pressed(&keys) {
        driver.paused = !driver.paused;
    }
    let status = if driver.paused {
        "Paused"
    } else {
        "Running · W/S move"
    };
    hud.status(status);
}

fn step(
    mut driver: NonSendMut<Driver>,
    keys: Res<ButtonInput<KeyCode>>,
    exit: MessageWriter<AppExit>,
) {
    let Driver {
        simulation,
        input,
        paused,
    } = &mut *driver;
    if *paused {
        return;
    }
    let direction = i8::from(keys.pressed(KeyCode::KeyW)) - i8::from(keys.pressed(KeyCode::KeyS));
    let result = (|| {
        if let Some((name, speed)) = input {
            simulation.set_real_input(name, f64::from(direction) * *speed)?;
        }
        simulation.step(STEP)
    })();
    if let Err(error) = result {
        *paused = true;
        fail(exit, error);
    }
}

fn sample(
    mut driver: NonSendMut<Driver>,
    mut frame: ResMut<Snapshot>,
    exit: MessageWriter<AppExit>,
) {
    let time = driver.simulation.time();
    if frame.time == Some(time) {
        return;
    }
    match driver.simulation.poses() {
        Ok(poses) => {
            frame.poses.clear();
            frame.poses.extend_from_slice(poses);
            frame.time = Some(time);
        }
        Err(error) => fail(exit, error),
    }
}

fn publish(world: &mut World, mut previous: Local<Option<f64>>) {
    world.resource_scope(|world, frame: Mut<Snapshot>| {
        if *previous != frame.time {
            match apply_frame(world, &frame.poses) {
                Ok(()) => *previous = frame.time,
                Err(error) => {
                    eprintln!("Rumoca world: {error}");
                    world.write_message(AppExit::error());
                }
            }
        }
    });
}

fn attach_markers(
    mut commands: Commands,
    marker: Res<Marker>,
    actors: Query<Entity, Added<SimulationEntity>>,
) {
    for actor in &actors {
        commands.entity(actor).insert((
            Mesh3d(marker.shape.clone()),
            MeshMaterial3d(marker.material.clone()),
        ));
    }
}

fn orbit(
    mut camera: Single<(&mut Transform, &mut OrbitCamera)>,
    actors: Query<&Transform, (With<SimulationEntity>, Without<OrbitCamera>)>,
    buttons: Res<ButtonInput<MouseButton>>,
    motion: Res<AccumulatedMouseMotion>,
    scroll: Res<AccumulatedMouseScroll>,
) {
    let (transform, orbit) = &mut *camera;
    if buttons.pressed(MouseButton::Left) {
        orbit.yaw -= motion.delta.x * 0.008;
        orbit.tilt = (orbit.tilt + motion.delta.y * 0.006).clamp(0.08, 1.48);
    }
    orbit.distance = (orbit.distance * (-scroll.delta.y * 0.12).exp()).clamp(0.7, 30.0);
    let count = actors.iter().len();
    let focus = actors.iter().map(|pose| pose.translation).sum::<Vec3>() / count.max(1) as f32;
    let range = orbit.distance * orbit.tilt.cos();
    let offset = Vec3::new(
        range * orbit.yaw.sin(),
        orbit.distance * orbit.tilt.sin(),
        range * orbit.yaw.cos(),
    );
    **transform = Transform::from_translation(focus + offset).looking_at(focus, Vec3::Y);
}
