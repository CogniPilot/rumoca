//! Continue the surveyed channel across the neighbouring districts. The
//! same clipped polygons drive the river bed, contact faces and tree mask.
use super::{surface_triangle, water};
use crate::{
    geometry::ring,
    mesh::Mesh,
    patch::CELLS,
    preview::{
        corridor, glb,
        region::{self, Heights},
    },
    sites::TAPAWINGO,
};
use anyhow::{Context, Result, ensure};
use geo::{BooleanOps, BoundingRect, Coord, Intersects, MapCoords, Point, Polygon, Rect};
use glam::Vec2;
use serde_json::Value;
use std::{fs, path::Path};

fn banks(cache: &Path) -> Result<Vec<Polygon>> {
    let mut map: Value = serde_json::from_slice(&fs::read(cache.join("water.geojson"))?)?;
    let mut banks = Vec::new();
    for feature in map["features"]
        .as_array_mut()
        .context("Missing shoreline features")?
    {
        // This channel's grade is specific to the Wabash, not adjacent ponds.
        let tags = &feature["properties"];
        if tags["water"] != "river" || tags["name"] != "Wabash River" {
            continue;
        }
        for polygon in corridor::polygons(feature["geometry"].take())? {
            banks.push(polygon.map_coords(|p| {
                let [x, y] = TAPAWINGO.local(p.x, p.y).map(f64::from);
                Coord { x, y }
            }));
        }
    }
    ensure!(!banks.is_empty(), "Missing Wabash shoreline");
    Ok(banks)
}

// Limit long, skinny triangles in the free-surface lookup to a single
// district. Skip the entire central block, whose water was already exported.
fn clip(banks: &[Polygon], step: f32) -> Vec<Polygon> {
    let coord = |i: i32| f64::from(i as f32 * step);
    let size = CELLS as i32;
    let half = region::BLOCK as i32 / 2;
    let mut pieces = Vec::new();
    for j in (0..region::ROWS - 1).step_by(CELLS) {
        let z = region::TOP + j as i32;
        for i in (0..region::COLS - 1).step_by(CELLS) {
            let x = region::LEFT + i as i32;
            if (-half..half).contains(&x) && (-half..half).contains(&z) {
                continue;
            }
            let rect =
                Rect::new([coord(x), coord(-z - size)], [coord(x + size), coord(-z)]).to_polygon();
            for bank in banks {
                pieces.extend(bank.intersection(&rect));
            }
        }
    }
    pieces
}

fn carve(grid: &mut Heights, piece: &Polygon, trees: &mut Vec<[f32; 5]>) -> Result<()> {
    let bounds = piece.bounding_rect().context("Empty channel")?;
    let inside = |x: f32, y: f32| {
        let point = Point::new(f64::from(x), f64::from(y));
        bounds.intersects(&point) && piece.intersects(&point)
    };
    trees.retain(|&[x, y, ..]| !inside(x, y));
    let step = grid.step();
    let sample = |x: f64| (x / f64::from(step)).round() as i32;
    let half = region::BLOCK as i32 / 2;
    for j in sample(bounds.min().y)..=sample(bounds.max().y) {
        let north = j as f32 * step;
        for i in sample(bounds.min().x)..=sample(bounds.max().x) {
            let east = i as f32 * step;
            if i.abs().max(j.abs()) > half && inside(east, north) {
                let bed = water(north, grid.at(east, -north))[1];
                grid.lower(east, -north, bed);
            }
        }
    }
    Ok(())
}

fn surface(mesh: &mut Mesh, piece: &Polygon) -> Result<()> {
    let mut points = ring(piece.exterior());
    let mut holes = Vec::new();
    for hole in piece.interiors() {
        holes.push(points.len());
        points.extend(ring(hole));
    }
    let [_, _, r, g, b, ..] = water(0., 0.);
    let faces = earcutr::earcut(points.as_flattened(), &holes, 2)?;
    for face in faces.as_chunks::<3>().0 {
        surface_triangle(mesh, face.map(|i| Vec2::from_array(points[i])), [r, g, b]);
    }
    Ok(())
}

pub(in crate::preview) fn extend(
    grid: &mut Heights,
    cache: &Path,
    trees: &mut Vec<[f32; 5]>,
    path: &Path,
) -> Result<()> {
    let mut mesh = Mesh::default();
    for piece in clip(&banks(cache)?, grid.step()) {
        carve(grid, &piece, trees)?;
        surface(&mut mesh, &piece)?;
    }
    let (mut doc, mut bin) = glb::decode(&fs::read(path)?)?;
    let len = bin.len();
    mesh.append_solid(&mut doc, &mut bin, "Wabash");
    ensure!(
        bin.len() > len,
        "Wabash polygon outside the extended survey"
    );
    // Reuse the core material, including the Modelica waterFlow directive
    // consumed by both renderers and the inland contact exporter.
    let materials = doc["materials"]
        .as_array_mut()
        .context("Missing channel material")?;
    materials.pop();
    let id = materials
        .iter()
        .position(|m| m["extras"]["waterFlow"].is_array())
        .context("Missing Wabash flow")?;
    let part = doc["meshes"][0]["primitives"]
        .as_array_mut()
        .and_then(|p| p.last_mut())
        .context("Missing water primitive")?;
    part["material"] = Value::from(id);
    fs::write(path, glb::encode(&mut doc, &bin)?)?;
    Ok(())
}

#[test]
fn districts_meet_the_core_without_flooding_it_or_filling_islands() -> Result<()> {
    use geo::Area;
    let core = Rect::new([-64.; 2], [64.; 2]).to_polygon();
    let outside = Rect::new([-110., -120.], [10., -20.]).to_polygon();
    let island = Rect::new([-87., -107.], [-80., -99.]).to_polygon();
    let channel = Polygon::new(outside.exterior().clone(), vec![island.exterior().clone()]);
    let expected = channel.difference(&core).unsigned_area();
    let pieces = clip(&[channel], 1.);
    let mut mesh = Mesh::default();
    for piece in &pieces {
        assert_eq!(piece.intersection(&core).unsigned_area(), 0.);
        assert!(!piece.intersects(&Point::new(-84., -102.)));
        surface(&mut mesh, piece)?;
    }
    assert!(pieces.iter().any(|p| p.intersects(&Point::new(-43., -64.))));
    // Measure the emitted faces, including their winding and vertical grade.
    let (doc, bytes) = glb::decode(&mesh.glb())?;
    let stride = doc["bufferViews"][0]["byteStride"].as_u64().unwrap() as usize;
    let mut area = 0.;
    for face in bytes.chunks_exact(3 * stride) {
        let [a, b, c] = [0, stride, stride * 2].map(|i| {
            let float = |n: usize| f32::from_le_bytes(face[i + n..i + n + 4].try_into().unwrap());
            let p = Vec2::new(float(0), -float(8));
            assert_eq!(float(4), water(p.y, 0.)[0]);
            p
        });
        let signed = (b - a).perp_dot(c - a);
        assert!(signed > 0.);
        area += f64::from(signed) * 0.5;
    }
    assert!((area - expected).abs() < 0.01);
    Ok(())
}
