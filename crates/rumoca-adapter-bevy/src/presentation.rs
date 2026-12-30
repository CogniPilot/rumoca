use bevy_ecs::prelude::Component;
use serde::Deserialize;

#[cfg(feature = "transform")]
use crate::{Error, Result, enu_vector};
#[cfg(feature = "camera")]
use bevy_camera::{Camera, Camera3d, PerspectiveProjection, Projection};
#[cfg(feature = "camera")]
use bevy_ecs::prelude::World;
#[cfg(feature = "transform")]
use bevy_math::{Quat, Vec3};
#[cfg(feature = "transform")]
use bevy_transform::components::Transform;
#[cfg(feature = "camera")]
use std::collections::BTreeMap;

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
    #[serde(default)]
    pub level_horizon: bool,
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

#[cfg(feature = "transform")]
impl CameraView {
    pub fn transform(&self, anchor: Transform, frame: Transform) -> Result<Transform> {
        let rotation = if matches!(self.mode, CameraMode::Orbit)
            && self.orbit.is_some_and(|orbit| orbit.level_horizon)
        {
            let axis = frame.rotation * Vec3::X;
            let heading = if axis.x * axis.x + axis.z * axis.z > 1e-10 {
                (-axis.z).atan2(axis.x)
            } else {
                0.0
            };
            Quat::from_rotation_y(heading)
        } else {
            frame.rotation
        };
        let forward = rotation * enu_vector(self.forward);
        let up = rotation * enu_vector(self.up);
        let origin = anchor.translation + rotation * enu_vector(self.offset);
        if !origin.is_finite()
            || !forward.is_normalized()
            || !up.is_normalized()
            || forward.dot(up).abs() > 1e-5
            || !(self.fov_degrees > 0.0 && self.fov_degrees < 180.0)
        {
            return Err(Error::InvalidCamera(self.id.clone()));
        }
        let transform = match self.mode {
            CameraMode::Orbit => {
                let orbit = self
                    .orbit
                    .ok_or_else(|| Error::InvalidCamera(self.id.clone()))?;
                let side = up.cross(forward);
                let range = orbit.distance * orbit.tilt.cos();
                let position = origin
                    + range * (forward * orbit.angle.cos() + side * orbit.angle.sin())
                    + up * orbit.distance * orbit.tilt.sin();
                if !position.is_finite()
                    || orbit.min_distance <= 0.0
                    || !(orbit.min_distance..=orbit.max_distance).contains(&orbit.distance)
                {
                    return Err(Error::InvalidCamera(self.id.clone()));
                }
                Transform::from_translation(position).looking_at(origin, up)
            }
            CameraMode::FirstPerson => Transform::from_translation(origin).looking_to(forward, up),
        };
        Ok(transform)
    }
}

#[cfg(feature = "camera")]
/// Mount one presentation on a fresh scene. Views whose anchors are not
/// installed are skipped. The first available camera becomes active.
pub fn mount_presentation(
    world: &mut World,
    presentation: &Presentation,
    anchors: &BTreeMap<&str, Transform>,
) -> Result<()> {
    if presentation.version != 1 {
        return Err(Error::PresentationVersion(presentation.version));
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
            ..Default::default()
        });
        world.spawn((
            Camera3d::default(),
            Camera {
                is_active: index == 0,
                ..Default::default()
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
