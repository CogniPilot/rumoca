//! Live poses and recorded poses share one rig, input map and mounted cameras.
use super::{Picker, ui::Status};
use crate::{
    assets::Rig,
    runner::{Control, Stream},
    terrain::{Scenery, Surfaces},
};
use bevy::{
    input::mouse::{AccumulatedMouseMotion, AccumulatedMouseScroll},
    prelude::*,
};
use rumoca_adapter_bevy::{CameraMode, Presentation};
use rumoca_lab_bevy::Result;
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs, io,
    path::{Path, PathBuf},
};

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

pub struct Setup {
    pub preview: PathBuf,
    pub presentation: PathBuf,
    pub executable: Option<PathBuf>,
    pub timings: bool,
}

#[derive(Deserialize)]
struct Trace {
    frame: String,
    format: String,
    times: Vec<f32>,
    poses: Vec<Vec<f32>>,
}

struct Replay {
    frames: Vec<Vec<Transform>>,
    times: Vec<f32>,
    clock: f32,
}

impl Replay {
    fn open(path: &Path, count: usize) -> Result<Self> {
        let trace: Trace = serde_json::from_slice(&fs::read(path.join("poses.json"))?)?;
        if trace.frame != "ENU"
            || trace.format != "rumoca.render.trace.v1"
            || trace.times.len() < 2
            || trace.times.len() != trace.poses.len()
            || trace.times.windows(2).any(|pair| pair[0] >= pair[1])
            || trace.times.iter().any(|t| !t.is_finite())
            || trace
                .poses
                .iter()
                .any(|p| p.len() != count * 7 || p.iter().any(|v| !v.is_finite()))
        {
            return Err(io::Error::other("Expected a matching ENU pose trace").into());
        }
        let frames = trace
            .poses
            .iter()
            .map(|row| {
                row.chunks_exact(7)
                    .map(|p| {
                        Transform::from_xyz(p[0], p[1], p[2])
                            .with_rotation(Quat::from_xyzw(p[4], p[5], p[6], p[3]).normalize())
                    })
                    .collect()
            })
            .collect();
        Ok(Self {
            frames,
            times: trace.times,
            clock: 0.,
        })
    }

    fn advance(&mut self, dt: f32) -> &[Transform] {
        self.clock = (self.clock + dt) % self.times.last().copied().unwrap_or(1.);
        &self.frames[self
            .times
            .partition_point(|t| *t <= self.clock)
            .saturating_sub(1)]
    }
}

enum Source {
    Live(super::walking::Walker),
    Replay(Replay),
    Failed(String),
}

#[derive(Component)]
pub(super) struct Link;

#[derive(Resource)]
pub struct Mounted {
    root: Entity,
    origin: Transform,
    bodies: Vec<Entity>,
    anchors: BTreeMap<String, (usize, Transform)>,
    views: Presentation,
    camera_index: usize,
    source: Source,
}

fn basis() -> Quat {
    Quat::from_rotation_x(-std::f32::consts::FRAC_PI_2)
}

impl ModelPresentation {
    fn anchors(&self, rig: &Rig) -> Result<BTreeMap<String, (usize, Transform)>> {
        self.anchors
            .iter()
            .map(|(name, definition)| {
                let (body, mut pose) = if let Some(body) = &definition.body {
                    let index = rig
                        .body_names
                        .iter()
                        .position(|candidate| candidate == body)
                        .ok_or_else(|| {
                            io::Error::other(format!("Camera anchor body {body} is missing"))
                        })?;
                    (index, Transform::IDENTITY)
                } else if let Some(visual) =
                    definition.mesh.as_deref().and_then(|mesh| rig.visual(mesh))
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

impl Setup {
    pub fn mount(
        &self,
        surfaces: &Surfaces,
        origin: Transform,
        parent: Entity,
        meshes: &mut Assets<Mesh>,
        materials: &mut Assets<StandardMaterial>,
        commands: &mut Commands,
    ) -> Result<()> {
        let rig = Rig::open(&self.preview.join("scene.json"))?;
        let presentation: ModelPresentation =
            serde_json::from_slice(&fs::read(&self.presentation)?)?;
        if presentation.views.version != 1 || presentation.views.cameras.is_empty() {
            return Err(io::Error::other("Expected a model presentation with camera views").into());
        }
        let anchors = presentation.anchors(&rig)?;
        let source = if let Some(executable) = &self.executable
            && !surfaces.support_surfaces.is_empty()
        {
            let stream = Stream::new(executable, self.preview.join("sonic-policy"))?;
            Source::Live(super::walking::Walker::new(stream, self.timings))
        } else {
            Source::Replay(Replay::open(&self.preview, rig.body_names.len())?)
        };
        let parts = rig.load_parts(
            &self.preview.join("vendor/a3_ultra_p1d0"),
            &presentation.hidden_visuals,
            meshes,
            materials,
        )?;
        let root = commands
            .spawn((
                ChildOf(parent),
                Transform::from_rotation(basis()),
                Visibility::Hidden,
            ))
            .id();
        let bodies: Vec<_> = rig
            .body_names
            .iter()
            .map(|name| {
                commands
                    .spawn((
                        Name::new(name.clone()),
                        ChildOf(root),
                        Link,
                        Transform::IDENTITY,
                        Visibility::Inherited,
                    ))
                    .id()
            })
            .collect();
        for part in parts {
            commands.spawn((
                ChildOf(bodies[part.body]),
                Mesh3d(part.mesh),
                MeshMaterial3d(part.material),
                part.transform,
            ));
        }
        commands.insert_resource(Mounted {
            root,
            origin,
            bodies,
            anchors,
            views: presentation.views,
            camera_index: 0,
            source,
        });
        Ok(())
    }
}

impl Mounted {
    fn control(&mut self, keys: &ButtonInput<KeyCode>, paused: bool) -> Result<()> {
        for key in keys.get_just_pressed() {
            let code = format!("{key:?}");
            let Some(action) = self.views.actions.iter().find(|a| a.keys.contains(&code)) else {
                continue;
            };
            if action.id == "cycleCamera" {
                self.camera_index =
                    super::view::next_camera(self.camera_index, self.views.cameras.len());
            } else if let Source::Live(walker) = &self.source
                && !paused
            {
                let motion = match action.id.as_str() {
                    "forward" => "forward",
                    "backward" => "backward",
                    "left" => "left",
                    "right" => "right",
                    _ => continue,
                };
                walker.stream.send(Control::Motion(motion))?;
            }
        }
        if let Source::Live(walker) = &mut self.source {
            if walker.paused != paused {
                walker.stream.send(Control::Pause(paused))?;
                walker.paused = paused;
            }
            if keys.just_pressed(KeyCode::KeyR) {
                walker.stream.send(Control::Reset)?;
            }
        }
        Ok(())
    }

    fn animate(
        &mut self,
        dt: f32,
        scenery: &Scenery,
        surfaces: &Surfaces,
        links: &mut Query<&mut Transform, With<Link>>,
        visible: &mut Query<&mut Visibility>,
    ) -> Result<()> {
        let poses = match &mut self.source {
            Source::Live(walker) => {
                let Some(poses) =
                    walker.advance(self.origin, scenery, surfaces, self.bodies.len())?
                else {
                    return Ok(());
                };
                poses
            }
            Source::Replay(replay) => replay.advance(dt),
            Source::Failed(_) => return Ok(()),
        };
        for (&body, &pose) in self.bodies.iter().zip(poses) {
            *links.get_mut(body)? = pose;
        }
        *visible.get_mut(self.root)? = Visibility::Inherited;
        Ok(())
    }

    fn anchor(&self, name: &str, links: &Query<&Transform, With<Link>>) -> Option<Transform> {
        if name == "root" {
            return Some(self.origin);
        }
        let (body, local) = self.anchors.get(name)?;
        let t = links.get(self.bodies[*body]).ok()?.mul_transform(*local);
        Some(
            self.origin.mul_transform(
                Transform::from_translation(basis() * t.translation)
                    .with_rotation(basis() * t.rotation * basis().inverse()),
            ),
        )
    }
}

pub(super) fn animate(
    rig: Option<ResMut<Mounted>>,
    picker: Res<Picker>,
    catalog: Res<super::Catalog>,
    time: Res<Time>,
    keys: Res<ButtonInput<KeyCode>>,
    scene: Scenery,
    mut links: Query<&mut Transform, With<Link>>,
    mut visible: Query<&mut Visibility>,
    mut text: Query<&mut Text, With<Status>>,
) {
    let Some(mut rig) = rig else { return };
    let surfaces = &catalog.worlds[picker.world].surfaces;
    let dt = if picker.paused { 0. } else { time.delta_secs() };
    let result = rig
        .control(&keys, picker.paused)
        .and_then(|_| rig.animate(dt, &scene, surfaces, &mut links, &mut visible));
    if let Err(error) = result {
        error!("{error}");
        rig.source = Source::Failed(error.to_string());
    }
    if let Ok(mut label) = text.single_mut() {
        let status = match &rig.source {
            Source::Failed(error) => error.as_str(),
            Source::Live(walker) => walker.status.as_str(),
            Source::Replay(_) => "Modelica pose replay   |   V camera",
        };
        if label.0 != status {
            label.0 = status.to_owned();
        }
    }
}

pub(super) fn camera(
    pad: Res<super::pad::Pad>,
    rig: Option<ResMut<Mounted>>,
    links: Query<&Transform, With<Link>>,
    mut camera: Single<
        (&mut Transform, &mut Projection),
        (With<super::SimulationCamera>, Without<Link>),
    >,
    buttons: Res<ButtonInput<MouseButton>>,
    motion: Res<AccumulatedMouseMotion>,
    scroll: Res<AccumulatedMouseScroll>,
) {
    let Some(mut rig) = rig else { return };
    let index = rig.camera_index;
    let view = &rig.views.cameras[index];
    let Some(anchor) = rig.anchor(&view.anchor, &links) else {
        return;
    };
    let Some(frame) = rig.anchor(&view.frame, &links) else {
        return;
    };
    let view = &mut rig.views.cameras[index];
    let input = super::view::camera_input(motion.delta, pad.zoom(scroll.delta.y));
    if let Some(orbit) = &mut view.orbit {
        if !pad.active() && buttons.pressed(MouseButton::Left) {
            (orbit.angle, orbit.tilt) = input.rotate(orbit.angle, orbit.tilt, [0.04, 1.4]);
        }
        orbit.distance = input.distance(orbit.distance, orbit.min_distance, orbit.max_distance);
    }
    let mut adjusted = view.clone();
    if let Some(orbit) = &mut adjusted.orbit {
        orbit.angle += pad.controller.look.x;
        orbit.tilt = input.elevation(orbit.tilt, pad.controller.look.y);
    }
    if let Ok(mut t) = adjusted.transform(anchor, frame) {
        if adjusted.orbit.is_none() {
            t.rotation *= pad.controller.orientation();
        }
        *camera.0 = t
    }
    if let Projection::Perspective(projection) = &mut *camera.1 {
        projection.fov = view.fov_degrees.to_radians();
        projection.near = if matches!(view.mode, CameraMode::FirstPerson) {
            0.02
        } else {
            0.05
        };
    }
}
