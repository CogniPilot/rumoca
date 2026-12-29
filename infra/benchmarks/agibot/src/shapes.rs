// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Contact approximations for the 33-capsule carry layout. Each sole
//! uses seven contacts spanning the authored toe, heel and side points.
use super::LINKS;
use anyhow::{Context, Result, ensure};
use glam::{DQuat, DVec3 as V};
use rumoca_import_robot::{
    assembly::{Link, Shape},
    literal::constant,
};

pub(super) struct Capsule {
    pub a: V,
    pub b: V,
    pub radius: f64,
}

fn capsule(a: [f64; 3], b: [f64; 3], radius: f64) -> Capsule {
    Capsule {
        a: a.into(),
        b: b.into(),
        radius,
    }
}

fn sole(link: &Link) -> Result<Vec<Capsule>> {
    let mut feet = Vec::new();
    for shape in &link.collisions {
        if let Shape::Sphere(r) = shape.part.shape {
            feet.push((shape.part.pose.position, r));
        }
    }
    ensure!(feet.len() == 13, "expected thirteen sole spheres");
    [(0, 0), (1, 1), (2, 2), (3, 3), (4, 8), (5, 9), (6, 7)]
        .iter()
        .map(|&(i, j)| {
            let (a, radius) = feet[i];
            let (b, other) = feet[j];
            ensure!(radius == other);
            Ok(Capsule { a, b, radius })
        })
        .collect()
}

pub(super) fn layout(links: &[Link]) -> Result<Vec<Capsule>> {
    let mut c = vec![capsule([0., 0., -0.11], [0., 0., -0.16], 0.082)];
    for i in [6, 12] {
        c.push(capsule([0., 0., -0.005], [0., 0., -0.045], 0.066));
        c.push(capsule([0., 0., -0.10], [0., 0., -0.29], 0.068));
        c.push(capsule([0., 0., 0.], [0., 0., -0.20], 0.059));
        c.push(capsule([0., 0., -0.26], [0., 0., -0.365], 0.039));
        c.extend(sole(
            links
                .iter()
                .find(|x| x.name == LINKS[i])
                .context("missing foot")?,
        )?);
    }
    c.push(capsule([0.022, 0., 0.096], [0.022, 0., 0.249], 0.114));
    c.push(capsule([0.041, 0., 0.48], [0.041, 0., 0.55], 0.092));
    for side in [1., -1.] {
        c.push(capsule([0., 0., 0.065], [0., 0., -0.087], 0.046));
        c.push(capsule([0.018, 0., -0.01], [0.121, 0., -0.01], 0.044));
        c.push(capsule([-0.004, 0., 0.], [0.054, 0., 0.], 0.036));
        c.push(capsule([0.074, 0., 0.], [0.192, -0.018 * side, 0.], 0.037));
    }
    Ok(c)
}

pub(super) fn emit(c: &[Capsule], s: &mut String) -> Result<()> {
    ensure!(c.len() == 33);
    constant(
        s,
        "geomCenter",
        &c.iter()
            .map(|c| ((c.a + c.b) * 0.5).to_array())
            .collect::<Vec<_>>(),
    )?;
    constant(
        s,
        "geomHalfLength",
        &c.iter()
            .map(|c| c.a.distance(c.b) * 0.5)
            .collect::<Vec<_>>(),
    )?;
    let rotations = c
        .iter()
        .map(|c| {
            let [x, y, z, w] =
                DQuat::from_rotation_arc(V::Z, (c.b - c.a).try_normalize().unwrap_or(V::Z))
                    .to_array();
            [w, x, y, z]
        })
        .collect::<Vec<_>>();
    constant(s, "geomOrientation", &rotations)?;
    constant(s, "radius", &c.iter().map(|c| c.radius).collect::<Vec<_>>())?;
    Ok(())
}
