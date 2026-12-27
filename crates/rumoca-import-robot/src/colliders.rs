// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::{
    assembly::{Assembly, Part, Shape},
    assets::Cache,
    geometry,
    literal::Literal,
    report::Report,
    tree::Tree,
};
use anyhow::{Result, ensure};
use glam::DVec3;
use std::collections::BTreeSet;

struct Hull {
    center: [f64; 3],
    bound: f64,
    sweep: f64,
    points: Vec<[f64; 3]>,
}

fn local_points(p: &Part, cache: &mut Cache, report: &mut Report) -> Result<(Vec<DVec3>, f64)> {
    match &p.shape {
        Shape::Box(size) => Ok((geometry::corners(*size).to_vec(), 0.)),
        Shape::Sphere(r) => Ok((vec![DVec3::ZERO], *r)),
        Shape::Capsule { radius, length } => {
            let v = 0.5 * length * DVec3::Z;
            Ok((vec![-v, v], *radius))
        }
        other => {
            let surfaces = cache.shapes(other)?;
            let mut seen = BTreeSet::new();
            let points = surfaces
                .iter()
                .flat_map(|s| s.mesh.positions.iter())
                .filter(|p| seen.insert(p.map(|x| if x == 0. { 0 } else { x.to_bits() })))
                .map(|p| glam::Vec3::from_array(*p).as_dvec3())
                .collect();
            match other{
                Shape::Cylinder{..}|Shape::Ellipsoid(_)=>report.note("collision.sampled",&p.name,
                    "Collision uses the convex hull of the tessellated primitive."),
                _=>report.note("collision.convex",&p.name,
                    "Collision uses the convex hull of the mesh vertices. Split concave shapes into convex parts."),
            }
            Ok((points, 0.))
        }
    }
}

fn hull(p: &Part, cache: &mut Cache, report: &mut Report) -> Result<Hull> {
    p.pose.validate()?;
    p.shape.validate()?;
    let (vertices, sweep) = local_points(p, cache, report)?;
    ensure!(!vertices.is_empty(), "empty hull");
    let center = vertices.iter().sum::<DVec3>() / (vertices.len() as f64);
    let bound = vertices
        .iter()
        .map(|v| center.distance(*v))
        .fold(0., f64::max)
        + sweep;
    let points = vertices
        .into_iter()
        .map(|v| p.pose.transform(v).to_array())
        .collect();
    Ok(Hull {
        points,
        center: p.pose.transform(center).to_array(),
        bound,
        sweep,
    })
}

pub(crate) fn prepare(
    tree: &mut Tree,
    assembly: &Assembly,
    cache: &mut Cache,
    report: &mut Report,
) -> Result<String> {
    let mut hulls = Vec::new();
    for (i, b) in tree.bodies.iter_mut().enumerate() {
        b.collisions.retain(|c| match hull(&c.part, cache, report) {
            Ok(h) => {
                hulls.push((i + 1, h));
                true
            }
            Err(e) => {
                report.error(
                    "collision.invalid",
                    &c.part.name,
                    format!("Skipped collision. {e:#}"),
                    "Check the asset directory, geometry dimensions and pose.",
                );
                false
            }
        });
    }
    if hulls.is_empty() {
        return Ok(String::new());
    }
    let pairs = tree.collision_pairs(assembly, report);
    let mut starts = vec![1usize];
    let mut vertices = Vec::new();
    let mut width = 1;
    for (_, h) in &hulls {
        vertices.extend_from_slice(&h.points);
        width = width.max(h.points.len());
        starts.push(1 + vertices.len());
    }
    let pair = if pairs.is_empty() {
        "fill(1,0,2)".into()
    } else {
        pairs.literal()?
    };
    vertices.push([0.; 3]);
    Ok(format!(
        ",\n      selfColliders=Rumoca.MultiBodyLie.Geometry.ConvexColliders(
        shapes={},pairs={},maxVertices={width},packedVertexCount={},
        body={},pair={pair},
        center={},
        bound={},sweep={},
        vertices=zeros(1,{width},3),vertexStart={},
        packedVertices={})",
        hulls.len(),
        pairs.len(),
        vertices.len() - 1,
        hulls
            .iter()
            .map(|(body, _)| *body)
            .collect::<Vec<_>>()
            .literal()?,
        hulls
            .iter()
            .map(|(_, h)| h.center)
            .collect::<Vec<_>>()
            .literal()?,
        hulls
            .iter()
            .map(|(_, h)| h.bound)
            .collect::<Vec<_>>()
            .literal()?,
        hulls
            .iter()
            .map(|(_, h)| h.sweep)
            .collect::<Vec<_>>()
            .literal()?,
        starts.literal()?,
        vertices.literal()?
    ))
}
