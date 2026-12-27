// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Source-independent robot description. Units are SI and local rotations
//! take a vector from the child frame to its parent frame.
use crate::{SpatialInertia, report::Report, spatial_inertia};
use anyhow::{Context, Result, ensure};
use glam::{DMat3, DQuat, DVec3};
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug, Default)]
pub struct Pose {
    pub position: DVec3,
    pub rotation: DQuat,
}

impl Pose {
    pub const IDENTITY: Self = Self {
        position: DVec3::ZERO,
        rotation: DQuat::IDENTITY,
    };
    pub fn translation(v: DVec3) -> Self {
        Self {
            position: v,
            ..Self::IDENTITY
        }
    }
    pub fn transform(self, p: DVec3) -> DVec3 {
        self.position + self.rotation * p
    }
    pub fn then(self, child: Self) -> Self {
        Self {
            position: self.transform(child.position),
            rotation: (self.rotation * child.rotation).normalize(),
        }
    }
    pub fn inverse(self) -> Self {
        let r = self.rotation.conjugate();
        Self {
            rotation: r,
            position: r * (-self.position),
        }
    }
    pub fn quaternion(self) -> [f64; 4] {
        let [x, y, z, w] = self.rotation.to_array();
        [w, x, y, z]
    }
    pub fn validate(self) -> Result<()> {
        ensure!(
            self.position.is_finite() && self.rotation.is_normalized(),
            "expected finite displacement and a unit rotation"
        );
        Ok(())
    }
}

#[derive(Clone, Debug)]
pub struct Mass {
    pub kg: f64,
    pub center: DVec3,
    pub tensor: DMat3,
}
impl Mass {
    pub fn new(kg: f64, frame: Pose, tensor: DMat3) -> Result<Self> {
        frame.validate()?;
        let r = DMat3::from_quat(frame.rotation);
        let mass = Self {
            kg,
            center: frame.position,
            tensor: r * tensor * r.transpose(),
        };
        mass.at(Pose::IDENTITY)?;
        Ok(mass)
    }
    pub fn at(&self, frame: Pose) -> Result<SpatialInertia> {
        let r = DMat3::from_quat(frame.rotation);
        spatial_inertia(
            self.kg,
            frame.transform(self.center),
            r * self.tensor * r.transpose(),
        )
    }
}

#[derive(Clone, Debug)]
pub struct Mesh {
    pub uri: String,
    pub scale: DVec3,
    pub digest: Option<String>,
}

#[derive(Clone, Debug)]
pub enum Shape {
    Sphere(f64),
    Box(DVec3),
    Cylinder {
        radius: f64,
        length: f64,
    },
    Capsule {
        radius: f64,
        length: f64,
    },
    Ellipsoid(DVec3),
    Mesh(Mesh),
    Triangles {
        vertices: Vec<[f32; 3]>,
        indices: Vec<u32>,
    },
}

impl Shape {
    pub fn validate(&self) -> Result<()> {
        let positive = |x: f64| x > 0. && x.is_finite();
        let ok = match self {
            Self::Sphere(r) => positive(*r),
            Self::Box(v) | Self::Ellipsoid(v) => v.is_finite() && v.min_element() > 0.,
            Self::Cylinder { radius, length } => positive(*radius) && positive(*length),
            Self::Capsule { radius, length } => {
                positive(*radius) && *length >= 0. && length.is_finite()
            }
            Self::Mesh(m) => {
                m.scale.is_finite() && m.scale.abs().min_element() > 0. && !m.uri.is_empty()
            }
            Self::Triangles { vertices, indices } => {
                vertices.iter().flatten().all(|x| x.is_finite())
                    && !indices.is_empty()
                    && indices.len() % 3 == 0
                    && indices.iter().all(|&i| (i as usize) < vertices.len())
            }
        };
        ensure!(ok, "invalid geometry dimensions or indices");
        Ok(())
    }
}

#[derive(Clone, Debug)]
pub struct Part {
    pub name: String,
    pub pose: Pose,
    pub shape: Shape,
    pub color: Option<[f64; 4]>,
}

#[derive(Clone, Debug)]
pub struct Collision {
    pub part: Part,
    pub group: u32,
    pub mask: u32,
}

#[derive(Clone, Debug)]
pub enum Drive {
    Effort {
        gear: f64,
    },
    Affine {
        gain: f64,
        stiffness: f64,
        damping: f64,
    },
    SampledPid {
        period: f64,
        speed: bool,
        p: f64,
        i: f64,
        d: f64,
        integral: [f64; 2],
        offset: f64,
    },
}

#[derive(Clone, Debug)]
pub struct Controller {
    pub drive: Drive,
    pub target: f64,
    pub command: [f64; 2],
    pub effort: [f64; 2],
}

impl Controller {
    pub const UNBOUNDED: [f64; 2] = [-1e60, 1e60];
    pub fn servo(gear: f64, gain: f64, stiffness: f64, damping: f64) -> Self {
        Self {
            drive: Drive::Affine {
                gain: gear * gain,
                stiffness: gear * gear * stiffness,
                damping: gear * gear * damping,
            },
            ..Self::effort(gear)
        }
    }
    pub fn intersect_effort(&mut self, [lo, hi]: [f64; 2], gear: f64) -> Result<()> {
        let (a, b) = (lo * gear, hi * gear);
        self.effort = [self.effort[0].max(a.min(b)), self.effort[1].min(a.max(b))];
        ensure!(
            self.effort[0] <= self.effort[1],
            "inconsistent force bounds"
        );
        Ok(())
    }

    pub fn effort(gear: f64) -> Self {
        Self {
            drive: Drive::Effort { gear },
            target: 0.,
            command: Self::UNBOUNDED,
            effort: Self::UNBOUNDED,
        }
    }
}

#[derive(Clone, Debug)]
pub struct Coupling {
    pub source: String,
    pub scale: f64,
    pub offset: f64,
}

#[derive(Clone, Debug)]
pub struct Joint {
    pub name: String,
    pub axis: DVec3,
    pub pivot: DVec3,
    pub range: Option<[f64; 2]>,
    pub damping: f64,
    pub armature: f64,
    pub position: f64,
    pub coupling: Option<Coupling>,
    pub controller: Option<Controller>,
}

impl Joint {
    /// Convert an authored pose at q_ref into a zero-angle mount about the same pivot.
    pub fn remove_reference(&self, mount: &mut Pose) {
        if self.position != 0. {
            let undo = DQuat::from_axis_angle(self.axis, -self.position);
            *mount = mount.then(Pose {
                position: self.pivot - undo * self.pivot,
                rotation: undo,
            });
        }
    }

    pub fn new(name: String, axis: DVec3) -> Result<Self> {
        Ok(Self {
            name,
            axis: axis.try_normalize().context("zero or invalid joint axis")?,
            pivot: DVec3::ZERO,
            range: None,
            damping: 0.,
            armature: 0.,
            position: 0.,
            coupling: None,
            controller: None,
        })
    }
}

#[derive(Clone, Debug, Default)]
pub struct Link {
    pub name: String,
    pub parent: Option<String>,
    pub mount: Pose,
    pub joint: Option<Joint>,
    pub mass: Option<Mass>,
    pub visuals: Vec<Part>,
    pub collisions: Vec<Collision>,
}

/// Coincidence of two local attachment frames. Axes are expressed in the
/// first attachment frame, translation before rotation.
#[derive(Clone, Debug)]
pub struct Closure {
    pub name: String,
    pub links: [String; 2],
    pub frames: [Pose; 2],
    pub constrained: [bool; 6],
    pub hinge: Option<DVec3>,
    pub range: Option<[f64; 2]>,
}

#[derive(Default, Debug)]
pub struct Assembly {
    pub closures: Vec<Closure>,
    pub sensors: Vec<crate::sensors::Sensor>,
    pub links: Vec<Link>,
    pub fixed_base: bool,
    pub pairs: Vec<(String, String)>,
    pub exclusions: Vec<(String, String)>,
    pub self_collision: bool,
    pub report: Report,
    pub license: Option<String>,
    pub step: Option<f64>,
    pub training_data: Option<String>,
    pub gravity: Option<[f64; 3]>,
}

impl Assembly {
    /// Attach a second description's visual geometry by name. The physics
    /// model retains all frames, control order, rest poses and collisions.
    pub fn attach_visuals(&mut self, other: Self) {
        for mut finding in other.report.findings {
            if matches!(
                finding.code,
                "mjcf.include"
                    | "mjcf.geom"
                    | "mjcf.asset"
                    | "mjcf.texture"
                    | "mjcf.body"
                    | "mjcf.frame"
            ) {
                finding.element = format!("visual source / {}", finding.element);
                self.report.findings.push(finding);
            }
        }
        let mut by_name: BTreeMap<_, _> = other
            .links
            .into_iter()
            .map(|l| (l.name, l.visuals))
            .collect();
        for link in &mut self.links {
            match by_name.remove(&link.name) {
                Some(parts) if !parts.is_empty() => link.visuals = parts,
                Some(_) => {}
                None => self.report.warn(
                    "visual.link",
                    &link.name,
                    "No matching visual link.",
                    "Align the link names in both models.",
                ),
            }
        }
        for (name, parts) in by_name {
            if !parts.is_empty() {
                self.report.warn(
                    "visual.orphan",
                    &name,
                    "Skipped visual with no matching body.",
                    "Use a visual description with matching link frames.",
                );
            }
        }
    }
}
