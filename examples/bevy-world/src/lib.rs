use bevy::prelude::*;
use serde::Deserialize;
use std::collections::{BTreeMap, BTreeSet};
use std::io;

#[cfg(not(target_arch = "wasm32"))]
pub mod fmu;
#[cfg(feature = "hud")]
pub mod hud;
#[cfg(all(
    any(feature = "web-scene", feature = "web-ocean"),
    target_arch = "wasm32"
))]
mod ocean_water;
#[cfg(all(feature = "web", target_arch = "wasm32"))]
mod web;
#[cfg(all(feature = "web-ocean", target_arch = "wasm32"))]
mod web_ocean;
#[cfg(all(feature = "web-scene", target_arch = "wasm32"))]
mod web_scene;

pub type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

#[derive(Component, Debug, PartialEq, Eq)]
pub struct SimulationEntity {
    pub id: u32,
    pub mesh: u32,
}

#[derive(Clone, Debug)]
pub struct EntityPose {
    pub id: u32,
    pub mesh: u32,
    pub position: [f64; 3],
    pub quaternion: [f64; 4],
}

pub fn enu_vector(vector: [f32; 3]) -> Vec3 {
    Vec3::new(vector[0], vector[2], -vector[1])
}

impl EntityPose {
    /// Decode one Render system pose in ENU metres with a scalar-first quaternion.
    pub fn from_enu_row(id: f64, mesh: f64, row: &[f64]) -> Result<Self> {
        fn identifier(value: f64) -> Result<u32> {
            if value.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(&value) {
                Ok(value as u32)
            } else {
                Err(io::Error::other(format!("Invalid ECS identifier {value}")).into())
            }
        }
        let [e, n, u, w, x, y, z] = row else {
            return Err(io::Error::other(
                "ECS pose needs seven ENU position and quaternion values",
            )
            .into());
        };
        Ok(Self {
            id: identifier(id)?,
            mesh: identifier(mesh)?,
            position: [*e, *n, *u],
            quaternion: [*w, *x, *y, *z],
        })
    }

    fn transform(&self) -> Result<Transform> {
        let position = enu_vector(self.position.map(|value| value as f32));
        let [w, x, y, z] = self.quaternion.map(|value| value as f32);
        let rotation = Quat::from_xyzw(x, y, z, w);
        if !position.is_finite() || !rotation.is_finite() || rotation.length_squared() < 1e-12 {
            return Err(io::Error::other(format!("Invalid pose for entity {}", self.id)).into());
        }
        let basis = Quat::from_rotation_x(-std::f32::consts::FRAC_PI_2);
        Ok(Transform::from_translation(position)
            .with_rotation(basis * rotation.normalize() * basis.inverse()))
    }
}

#[derive(Resource, Default)]
pub struct EntityRegistry(BTreeMap<u32, Entity>);

pub fn apply_frame(world: &mut World, poses: &[EntityPose]) -> Result<()> {
    let mut active = BTreeSet::new();
    let mut checked = Vec::with_capacity(poses.len());
    for pose in poses {
        if !active.insert(pose.id) {
            return Err(io::Error::other(format!("Duplicate entity {}", pose.id)).into());
        }
        checked.push((pose, pose.transform()?));
    }
    world.init_resource::<EntityRegistry>();
    world.resource_scope(|world, mut registry: Mut<EntityRegistry>| {
        registry.0.retain(|id, entity| {
            active.contains(id) || {
                world.despawn(*entity);
                false
            }
        });
        for (pose, transform) in checked {
            let identity = SimulationEntity {
                id: pose.id,
                mesh: pose.mesh,
            };
            let stored = registry
                .0
                .get(&pose.id)
                .and_then(|entity| world.get_entity_mut(*entity).ok());
            if let Some(mut entity) = stored {
                if entity.get::<SimulationEntity>() != Some(&identity) {
                    entity.insert(identity);
                }
                if entity.get::<Transform>() != Some(&transform) {
                    entity.insert(transform);
                }
            } else {
                registry
                    .0
                    .insert(pose.id, world.spawn((identity, transform)).id());
            }
        }
    });
    Ok(())
}

#[derive(Debug, Deserialize)]
pub struct Presentation {
    pub version: u32,
    pub cameras: Vec<CameraView>,
    pub audio: Vec<AudioEmitter>,
    pub actions: Vec<UiAction>,
}

#[derive(Component, Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct CameraView {
    pub id: String,
    pub label: String,
    pub mode: CameraMode,
    pub anchor: String,
    pub frame: String,
    pub forward: [f32; 3],
    pub up: [f32; 3],
    pub offset: [f32; 3],
    pub orbit: Option<Orbit>,
    pub fov_degrees: f32,
}

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum CameraMode {
    Orbit,
    FirstPerson,
}

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Orbit {
    pub angle: f32,
    pub tilt: f32,
    pub distance: f32,
    pub min_distance: f32,
    pub max_distance: f32,
}

#[derive(Component, Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct AudioEmitter {
    pub id: String,
    pub clip: String,
    pub mode: String,
    pub spatial: bool,
    pub reference_distance: f32,
    pub max_distance: f32,
}

#[derive(Component, Debug, Clone, Deserialize)]
pub struct UiAction {
    pub id: String,
    pub label: String,
    pub keys: Vec<String>,
}

impl CameraView {
    pub fn transform(&self, anchor: Transform, frame: Transform) -> Result<Transform> {
        let forward = frame.rotation * enu_vector(self.forward);
        let up = frame.rotation * enu_vector(self.up);
        let origin = anchor.translation + frame.rotation * enu_vector(self.offset);
        if !origin.is_finite()
            || !forward.is_normalized()
            || !up.is_normalized()
            || forward.dot(up).abs() > 1e-5
            || !(0.0..180.0).contains(&self.fov_degrees)
        {
            return Err(io::Error::other(format!("Invalid camera {}", self.id)).into());
        }
        let transform = match self.mode {
            CameraMode::Orbit => {
                let orbit = self
                    .orbit
                    .ok_or_else(|| io::Error::other("Orbit parameters required"))?;
                let side = up.cross(forward);
                let range = orbit.distance * orbit.tilt.cos();
                let position = origin
                    + range * (forward * orbit.angle.cos() + side * orbit.angle.sin())
                    + up * orbit.distance * orbit.tilt.sin();
                if !position.is_finite()
                    || orbit.min_distance <= 0.0
                    || !(orbit.min_distance..=orbit.max_distance).contains(&orbit.distance)
                {
                    return Err(io::Error::other(format!("Invalid orbit {}", self.id)).into());
                }
                Transform::from_translation(position).looking_at(origin, up)
            }
            CameraMode::FirstPerson => Transform::from_translation(origin).looking_to(forward, up),
        };
        Ok(transform)
    }
}

pub fn mount_presentation(
    world: &mut World,
    presentation: &Presentation,
    anchors: &BTreeMap<&str, Transform>,
) -> Result<()> {
    if presentation.version != 1 {
        return Err(io::Error::other("Unsupported presentation version").into());
    }
    let mut cameras = Vec::new();
    for view in &presentation.cameras {
        if let Some((anchor, frame)) = anchors
            .get(view.anchor.as_str())
            .zip(anchors.get(view.frame.as_str()))
        {
            cameras.push((view.clone(), view.transform(*anchor, *frame)?));
        }
    }
    for (index, (view, transform)) in cameras.into_iter().enumerate() {
        let projection = Projection::Perspective(PerspectiveProjection {
            fov: view.fov_degrees.to_radians(),
            ..default()
        });
        world.spawn((
            Camera3d::default(),
            Camera {
                is_active: index == 0,
                ..default()
            },
            projection,
            transform,
            view,
        ));
    }
    world.spawn_batch(presentation.audio.iter().cloned());
    world.spawn_batch(presentation.actions.iter().cloned());
    Ok(())
}

pub const AGIBOT_PRESENTATION: &str = include_str!(
    "../../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/presentation.json"
);
