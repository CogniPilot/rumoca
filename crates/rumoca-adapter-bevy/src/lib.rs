//! Presentation of committed Modelica snapshots in an existing Bevy world.
//!
//! The caller owns the simulation clock, workers and input authority. Submit
//! complete snapshots of active entities at accepted communication points.
//! Use [`apply_frame`] for one synchronous producer, or [`SimulationFrames`]
//! for sequenced worker results. The adapter only owns the entities it spawns.
//! Keep application-owned children outside those disposable hierarchies.

use bevy_ecs::prelude::Component;
#[cfg(feature = "transform")]
use bevy_math::{Quat, Vec3};
#[cfg(feature = "transform")]
use bevy_transform::components::Transform;
use std::fmt;

mod frames;
mod presentation;

pub use frames::{
    EntityRegistry, SimulationFrames, SimulationSession, apply_frame, present_latest,
};
#[cfg(feature = "app")]
pub use frames::{SimulationPlugin, SimulationSet};
#[cfg(feature = "camera")]
pub use presentation::mount_presentation;
pub use presentation::{AudioEmitter, CameraMode, CameraView, Orbit, Presentation, UiAction};

/// Immutable identity for mesh binding. A pose update leaves this component untouched.
#[derive(Component, Debug, PartialEq, Eq)]
#[component(immutable)]
#[cfg_attr(feature = "transform", require(Transform))]
pub struct SimulationEntity {
    pub id: u32,
    pub mesh: u32,
}

/// A published pose in ENU metres with a scalar-first quaternion.
/// The source values stay in double precision even with a display transform.
#[derive(Component, Clone, Debug, PartialEq)]
#[component(immutable)]
pub struct EntityPose {
    pub id: u32,
    pub mesh: u32,
    pub position: [f64; 3],
    pub quaternion: [f64; 4],
}

#[derive(Debug, PartialEq)]
pub enum Error {
    InvalidId(f64),
    InvalidRow,
    InvalidPose(u32),
    DuplicateId(u32),
    SequencedSource,
    #[cfg(feature = "transform")]
    InvalidCamera(String),
    #[cfg(feature = "camera")]
    PresentationVersion(u32),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidId(value) => write!(f, "Invalid ECS identifier {value}"),
            Self::InvalidRow => {
                f.write_str("ECS pose needs seven ENU position and quaternion values")
            }
            Self::InvalidPose(id) => write!(f, "Invalid pose for entity {id}"),
            Self::DuplicateId(id) => write!(f, "Duplicate entity {id}"),
            Self::SequencedSource => f.write_str("Default source already uses sequenced snapshots"),
            #[cfg(feature = "transform")]
            Self::InvalidCamera(id) => write!(f, "Invalid camera {id}"),
            #[cfg(feature = "camera")]
            Self::PresentationVersion(v) => write!(f, "Unsupported presentation version {v}"),
        }
    }
}

impl std::error::Error for Error {}

type Result<T> = std::result::Result<T, Error>;

#[cfg(feature = "transform")]
pub fn enu_vector(vector: [f32; 3]) -> Vec3 {
    Vec3::new(vector[0], vector[2], -vector[1])
}

impl EntityPose {
    /// Decode one active Render row. A lone entity and a placeholder mesh may
    /// both use zero. A capacity-based producer must first select active slots.
    pub fn from_enu_row(id: f64, mesh: f64, row: &[f64]) -> Result<Self> {
        fn identifier(value: f64) -> Result<u32> {
            if value.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(&value) {
                Ok(value as u32)
            } else {
                Err(Error::InvalidId(value))
            }
        }
        let [e, n, u, w, x, y, z] = row else {
            return Err(Error::InvalidRow);
        };
        let pose = Self {
            id: identifier(id)?,
            mesh: identifier(mesh)?,
            position: [*e, *n, *u],
            quaternion: [*w, *x, *y, *z],
        };
        pose.check()?;
        Ok(pose)
    }

    fn check(&self) -> Result<f64> {
        let norm_squared = self.quaternion.iter().map(|x| x * x).sum::<f64>();
        if !self.position.iter().all(|v| v.is_finite())
            || !norm_squared.is_finite()
            || norm_squared < 1e-12
        {
            return Err(Error::InvalidPose(self.id));
        }
        Ok(norm_squared)
    }

    /// Map ENU into the Bevy Y-up display frame without rounding the source component.
    #[cfg(feature = "transform")]
    pub fn transform(&self) -> Result<Transform> {
        let norm = self.check()?.sqrt();
        let position = enu_vector(self.position.map(|value| value as f32));
        if !position.is_finite() {
            return Err(Error::InvalidPose(self.id));
        }
        let [w, x, y, z] = self.quaternion.map(|value| (value / norm) as f32);
        let rotation = Quat::from_xyzw(x, y, z, w);
        let basis = Quat::from_rotation_x(-std::f32::consts::FRAC_PI_2);
        Ok(Transform::from_translation(position).with_rotation(basis * rotation * basis.inverse()))
    }
}
