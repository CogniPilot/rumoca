// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::pose;
use anyhow::{Context, Result, bail};
use glam::{DMat3, DVec3};
use hcdformat::{
    Hcdf, Visual, VisualAppearance,
    model::{
        Collision,
        geometry::{CollisionGeometry, VisualGeometry},
        inertial::Inertial,
    },
};
use rumoca_import_robot::{
    assembly::{Collision as Collider, Link, Mass, Mesh, Part, Shape},
    numbers::{parse, real, vector},
    report::Report,
};

fn required(field: &Option<String>) -> Result<&str> {
    field.as_deref().context("missing dimension")
}

pub(crate) fn mass(i: &Inertial) -> Result<Mass> {
    let kg = real(i.mass.as_deref().context("missing body mass")?)?;
    let [xx, xy, xz, yy, yz, zz] = parse(i.inertia.as_deref().context("missing inertia matrix")?)?;
    let tensor = DMat3::from_cols_array(&[xx, xy, xz, xy, yy, yz, xz, yz, zz]);
    Mass::new(kg, pose(i.inertia_origin.as_ref())?, tensor)
}

macro_rules! primitive {
    ($f:ident,$ty:ty) => {
        fn $f(g: &$ty) -> Result<Shape> {
            if let Some(b) = &g.box_ {
                return Ok(Shape::Box(DVec3::from(parse(required(&b.size)?)?)));
            }
            if let Some(s) = &g.sphere {
                return Ok(Shape::Sphere(real(required(&s.radius)?)?));
            }
            if let Some(e) = &g.ellipsoid {
                return Ok(Shape::Ellipsoid(DVec3::from(parse(required(&e.radii)?)?)));
            }
            if let Some(c) = &g.cylinder {
                return Ok(Shape::Cylinder {
                    radius: real(required(&c.radius)?)?,
                    length: real(required(&c.length)?)?,
                });
            }
            if let Some(c) = &g.capsule {
                return Ok(Shape::Capsule {
                    radius: real(required(&c.radius)?)?,
                    length: real(required(&c.length)?)?,
                });
            }
            bail!("missing or unsupported primitive")
        }
    };
}
primitive!(visual_shape, VisualGeometry);
primitive!(collision_shape, CollisionGeometry);

fn visual(v: &Visual, doc: &Hcdf, report: &mut Report) -> Result<Part> {
    let (shape, color) = match &v.appearance {
        VisualAppearance::Model { model, .. } => {
            if !model.submesh.is_empty() || !model.exclude_submesh.is_empty() {
                report.warn(
                    "hcdf.submesh",
                    &v.name,
                    "Preview includes the whole mesh.",
                    "Provide the selected submesh as a separate asset.",
                );
            }
            (
                Shape::Mesh(Mesh {
                    uri: model.uri.clone().context("missing visual URI")?,
                    digest: model.sha.clone(),
                    scale: DVec3::ONE,
                }),
                None,
            )
        }
        VisualAppearance::Primitive { geometry, color } => {
            let rgba = color.as_ref().and_then(|c| {
                c.rgba.as_deref().or_else(|| {
                    doc.color
                        .iter()
                        .find(|m| m.name == c.name)
                        .and_then(|m| m.rgba.as_deref())
                })
            });
            (
                visual_shape(geometry.as_ref().context("missing geometry")?)?,
                rgba.map(parse).transpose()?,
            )
        }
    };
    Ok(Part {
        name: v.name.clone(),
        shape,
        color,
        pose: pose(v.pose.as_ref())?,
    })
}

fn collision(name: &str, c: &Collision, report: &mut Report) -> Result<Collider> {
    let g = c.geometry.as_ref().context("missing collision geometry")?;
    let shape = if let Some(m) = &g.mesh {
        if m.submesh.is_some() {
            report.warn(
                "hcdf.submesh",
                name,
                "Collision uses the entire mesh.",
                "Split the collision submesh into its own file.",
            );
        }
        Shape::Mesh(Mesh {
            uri: m.uri.clone().context("missing collision URI")?,
            scale: vector(m.scale.as_deref(), [1.; 3])?.into(),
            digest: m.sha.clone(),
        })
    } else {
        collision_shape(g)?
    };
    if c.surface.is_some() {
        report.warn(
            "hcdf.surface",
            name,
            "Using the entity contact material.",
            "Review friction, restitution and contact stiffness in the receiving plant.",
        );
    }
    let part = Part {
        name: name.into(),
        shape,
        pose: pose(c.pose.as_ref())?,
        color: None,
    };
    Ok(Collider {
        part,
        group: 1,
        mask: 1,
    })
}

pub(crate) fn add(link: &mut Link, c: &hcdformat::Comp, doc: &Hcdf, report: &mut Report) {
    for v in &c.visual {
        match visual(v, doc, report) {
            Ok(part) => link.visuals.push(part),
            Err(e) => report.error(
                "hcdf.visual",
                &v.name,
                e.to_string(),
                "Check geometry, color and pose.",
            ),
        }
    }
    for (i, shape) in c.collision.iter().enumerate() {
        let name = format!(
            "{}/{}",
            link.name,
            shape.name.clone().unwrap_or_else(|| i.to_string())
        );
        match collision(&name, shape, report) {
            Ok(collider) => link.collisions.push(collider),
            Err(e) => report.error(
                "hcdf.collision",
                &name,
                e.to_string(),
                "Check the collision shape and pose.",
            ),
        }
    }
}
