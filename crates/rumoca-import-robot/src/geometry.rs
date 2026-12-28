// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::{
    assembly::Shape,
    stl::{self, Mesh},
};
use anyhow::{Result, bail, ensure};
use glam::DVec3;
use std::f64::consts::FRAC_PI_2;

pub(crate) fn corners(size: DVec3) -> [DVec3; 8] {
    std::array::from_fn(|i| {
        let sign = |bit| {
            if i & (1usize << bit) == 0usize {
                -0.5
            } else {
                0.5
            }
        };
        size * DVec3::new(sign(0), sign(1), sign(2))
    })
}

fn cuboid(size: DVec3) -> Result<Mesh> {
    let points = corners(size).map(|v| v.as_vec3().to_array());
    let mut idx = Vec::with_capacity(36);
    for [a, b, c, d] in [
        [0, 2, 3, 1],
        [4, 5, 7, 6],
        [0, 1, 5, 4],
        [2, 6, 7, 3],
        [0, 4, 6, 2],
        [1, 3, 7, 5],
    ] {
        idx.extend([a, b, c, a, c, d]);
    }
    stl::surface(&points, &idx)
}

/// Circles about local +Z. Axial end caps use a single vertex at the pole.
fn revolve(radii: DVec3, rings: &[(f64, f64)]) -> Result<Mesh> {
    const N: u32 = 32;
    let mut points = Vec::new();
    let mut idx = Vec::new();
    let mut base = 0;
    for (ring, &(radius, z)) in rings.iter().enumerate() {
        let offset = points.len() as u32;
        for j in 0..if radius == 0. { 1 } else { N } {
            let (s, c) = (std::f64::consts::TAU * f64::from(j) / f64::from(N)).sin_cos();
            let point = radii * DVec3::new(radius * c, radius * s, z);
            points.push(point.as_vec3().to_array());
        }
        if ring == 0 {
            base = offset;
            continue;
        }
        for j in 0..N {
            let (lower, upper) = (rings[ring - 1].0 > 0., radius > 0.);
            let next = (j + 1) % N;
            if lower {
                idx.extend([base + j, base + next, offset + next * u32::from(upper)]);
            }
            if upper {
                idx.extend([base + j * u32::from(lower), offset + next, offset + j]);
            }
        }
        base = offset;
    }
    stl::surface(&points, &idx)
}

fn rounded(radii: DVec3, half_segment: f64) -> Result<Mesh> {
    let mut rings = vec![(0., -1. - half_segment)];
    for sign in [-1., 1.] {
        for j in -7..=7 {
            if (j as f64) * sign < 0. || (j == 0 && sign > 0. && half_segment == 0.) {
                continue;
            }
            let (z, r) = (f64::from(j) * FRAC_PI_2 / 8.).sin_cos();
            rings.push((r, z + sign * half_segment));
        }
    }
    rings.push((0., 1. + half_segment));
    revolve(radii, &rings)
}

pub(crate) fn triangulate(shape: &Shape) -> Result<Mesh> {
    shape.validate()?;
    let mesh = match *shape {
        Shape::Sphere(r) => rounded(DVec3::splat(r), 0.),
        Shape::Ellipsoid(v) => rounded(v, 0.),
        Shape::Box(size) => cuboid(size),
        Shape::Cylinder { radius, length } => revolve(
            DVec3::new(radius, radius, length * 0.5),
            &[(0., -1.), (1., -1.), (1., 1.), (0., 1.)],
        ),
        Shape::Capsule { radius, length } => rounded(DVec3::splat(radius), length / (radius * 2.)),
        Shape::Triangles {
            ref vertices,
            ref indices,
        } => stl::surface(vertices, indices),
        Shape::Mesh(_) => bail!("expected a resolved surface"),
    }?;
    validate(&mesh)?;
    Ok(mesh)
}

pub(crate) fn validate(mesh: &Mesh) -> Result<()> {
    ensure!(
        !mesh.indices.is_empty()
            && mesh.indices.len().is_multiple_of(3)
            && mesh
                .indices
                .iter()
                .all(|&i| (i as usize) < mesh.positions.len()),
        "invalid faces in mesh"
    );
    ensure!(
        mesh.positions.len() == mesh.normals.len()
            && mesh
                .positions
                .iter()
                .chain(&mesh.normals)
                .flatten()
                .all(|v| v.is_finite()),
        "invalid vertices in mesh"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn normals_and_winding_are_outward() {
        for shape in [
            Shape::Sphere(1.),
            Shape::Box(DVec3::ONE),
            Shape::Cylinder {
                radius: 1.,
                length: 1.,
            },
            Shape::Capsule {
                radius: 1.,
                length: 1.,
            },
            Shape::Ellipsoid(DVec3::new(1., 2., 3.)),
        ] {
            let mesh = triangulate(&shape).unwrap();
            for tri in mesh.indices.as_chunks::<3>().0 {
                let [a, b, c] = tri.map(|i| glam::Vec3::from(mesh.positions[i as usize]));
                assert!((b - a).cross(c - a).dot(a) > 0., "{shape:?}");
            }
        }
    }
}
