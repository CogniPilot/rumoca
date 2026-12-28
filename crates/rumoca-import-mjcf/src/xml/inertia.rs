// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::attributes::{Defaults, Fields};
use anyhow::{Result, bail, ensure};
use glam::{DMat3, DVec3};
use rumoca_import_robot::{
    assembly::{Mass, Part, Pose, Shape},
    numbers::{parse, real},
};
use std::f64::consts::PI;

pub(super) fn explicit(d: &Defaults, a: &Fields) -> Result<Mass> {
    let tensor = if let Some(full) = a.get("fullinertia") {
        let [xx, yy, zz, xy, xz, yz] = parse(full)?;
        DMat3::from_cols_array(&[xx, xy, xz, xy, yy, yz, xz, yz, zz])
    } else {
        DMat3::from_diagonal(a.xyz("diaginertia")?)
    };
    Mass::new(real(a.at("mass")?)?, d.pose(a)?, tensor)
}

fn ellipsoid(v: DVec3) -> (f64, DVec3) {
    let volume = 4. * PI * v.x * v.y * v.z / 3.;
    (volume, (DVec3::splat(v.length_squared()) - v * v) / 5.)
}

fn rounded(r: f64, length: f64, caps: bool) -> (f64, DVec3) {
    let square = r * r;
    let shaft = PI * square * length;
    let ends = if caps { 4. * PI * r * square / 3. } else { 0. };
    let transverse = shaft * (3. * square + length * length) / 12.
        + ends * (0.4 * square + 0.25 * length * length + 0.375 * r * length);
    let axial = square * (shaft * 0.5 + ends * 0.4);
    (
        shaft + ends,
        DVec3::new(transverse, transverse, axial) / (shaft + ends),
    )
}

pub(super) fn inferred(p: &Part, a: &Fields) -> Result<Option<Mass>> {
    let density = a.number("density", 1000.)?;
    let specified = a.get("mass").map(real).transpose()?;
    if specified.unwrap_or(density) == 0. {
        return Ok(None);
    }
    let (volume, moments) = match p.shape {
        Shape::Box(v) => (
            v.x * v.y * v.z,
            (DVec3::splat(v.length_squared()) - v * v) / 12.,
        ),
        Shape::Sphere(r) => ellipsoid(DVec3::splat(r)),
        Shape::Ellipsoid(v) => ellipsoid(v),
        Shape::Cylinder { radius, length } => rounded(radius, length, false),
        Shape::Capsule { radius, length } => rounded(radius, length, true),
        _ => bail!("mesh mass inference requires a closed volume"),
    };
    let mass = specified.unwrap_or(density * volume);
    Mass::new(mass, p.pose, DMat3::from_diagonal(moments * mass)).map(Some)
}

pub(super) fn combine(parts: &[Mass]) -> Result<Mass> {
    let kg = parts.iter().map(|m| m.kg).sum::<f64>();
    ensure!(kg > 0., "expected a positive composite mass");
    let center = parts.iter().map(|m| m.kg * m.center).sum::<DVec3>() / kg;
    let tensor = parts.iter().fold(DMat3::ZERO, |t, m| {
        let d = m.center - center;
        let outer = DMat3::from_cols(d * d.x, d * d.y, d * d.z);
        t + m.tensor + (DMat3::IDENTITY * d.length_squared() - outer) * m.kg
    });
    Mass::new(kg, Pose::translation(center), tensor)
}
