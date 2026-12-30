//! Join OSM shoreline ways and triangulate the same shoreline used by the DEM mask.
use super::super::surface::{EXTENT, STEP};
use super::{Grid, SIZE, fetch, glb};
use crate::{mesh::Mesh, rules::alpine_basin};
use anyhow::{Context, Result, ensure};
use geo::{
    BooleanOps, BoundingRect, Contains, Distance, Euclidean, LineString, Point, Polygon, Rect,
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{collections::BTreeMap, fs, path::Path};

const URL: &str =
    "https://api.openstreetmap.org/api/0.6/map.json?bbox=-105.67250,40.29452,-105.62394,40.33196";

#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "lowercase")]
enum Element {
    Node {
        id: u64,
        lat: f64,
        lon: f64,
    },
    Way {
        id: u64,
        nodes: Vec<u64>,
        tags: Option<Value>,
    },
    Relation {
        members: Vec<Member>,
        tags: Option<Value>,
    },
}
#[derive(Deserialize)]
struct Member {
    #[serde(rename = "ref")]
    id: u64,
    role: String,
}
#[derive(Deserialize)]
struct Map {
    elements: Vec<Element>,
}

fn ring(mut parts: Vec<Vec<u64>>) -> Result<Vec<u64>> {
    let mut result = parts.pop().context("Missing outer shoreline")?;
    while !parts.is_empty() {
        let next = parts
            .iter()
            .position(|p| p.first() == result.last() || p.last() == result.last())
            .context("Disconnected lake boundary")?;
        let mut part = parts.swap_remove(next);
        if part.last() == result.last() {
            part.reverse();
        }
        result.extend(part.into_iter().skip(1));
    }
    ensure!(
        result.len() > 3 && result.last() == result.first(),
        "Incomplete lake boundary"
    );
    Ok(result)
}

fn shorelines(cache: &Path) -> Result<Vec<Polygon>> {
    let map: Map = serde_json::from_slice(&fetch(cache, "bear-lake-water.json", URL)?)?;
    let mut nodes = BTreeMap::new();
    let mut ways = BTreeMap::new();
    let mut rings = Vec::new();
    let mut relations = Vec::new();
    let lake = |tags: &Option<Value>| {
        tags.as_ref()
            .is_some_and(|v| v["natural"] == "water" && v["water"] == "lake")
    };
    for e in map.elements {
        match e {
            Element::Node { id, lat, lon } => {
                nodes.insert(id, super::local(lat, lon));
            }
            Element::Way { id, nodes, tags } => {
                if lake(&tags) {
                    rings.push(nodes.clone());
                }
                ways.insert(id, nodes);
            }
            Element::Relation { tags, members } if lake(&tags) => relations.push(members),
            _ => {}
        }
    }
    for members in relations {
        let parts = members
            .iter()
            .filter(|m| m.role == "outer")
            .map(|m| ways.get(&m.id).cloned().context("Missing lake way"))
            .collect::<Result<Vec<_>>>()?;
        rings.push(ring(parts)?);
    }
    let half = f64::from(SIZE / 2.);
    let bounds = Rect::new([-half; 2], [half; 2]).to_polygon();
    let mut result = Vec::new();
    for ids in rings {
        let xy = ids
            .iter()
            .map(|id| nodes.get(id).copied().context("Missing lake node"))
            .collect::<Result<Vec<_>>>()?;
        let area = Polygon::new(LineString::from(xy), vec![]);
        result.extend(area.intersection(&bounds));
    }
    ensure!(
        result.iter().any(|r| r.contains(&Point::new(0., 0.))),
        "Missing central lake"
    );
    Ok(result)
}

fn excavate(poly: &Polygon, grid: &mut Grid, water: &mut [bool]) -> Result<Option<f32>> {
    let b = poly.bounding_rect().context("Missing shoreline")?;
    let spacing = f64::from(SIZE) / EXTENT as f64;
    let cell = |p: f64| ((p / spacing + EXTENT as f64 / 2.).round() as usize).min(EXTENT);
    let mut samples = Vec::new();
    let mut cells = Vec::new();
    for j in cell(-b.max().y - 24.)..=cell(-b.min().y + 24.) {
        for i in cell(b.min().x - 24.)..=cell(b.max().x + 24.) {
            let xy = |i: usize| (i as f64 - EXTENT as f64 / 2.) * spacing;
            let point = Point::new(xy(i), -xy(j));
            let gap = Euclidean.distance(&point, poly.exterior());
            let k = j * STEP + i;
            let inside = poly.contains(&point);
            if inside {
                samples.push(grid.z[k]);
            }
            cells.push((k, if inside { -gap } else { gap }));
        }
    }
    if samples.is_empty() {
        return Ok(None);
    }
    samples.sort_by(f32::total_cmp);
    let level = samples[samples.len() / 2];
    for (k, distance) in cells {
        let [h, ..] = alpine_basin::evaluate([level.into(), grid.z[k].into(), distance]);
        grid.z[k] = h as f32;
        water[k] |= distance < spacing;
    }
    Ok(Some(level))
}

pub(super) fn export(cache: &Path, grid: &mut Grid, path: &Path) -> Result<Vec<bool>> {
    let mut mesh = Mesh::default();
    let mut mask = vec![false; grid.z.len()];
    let [_, r, g, b, roughness, shelter] = alpine_basin::evaluate([0.; 3]);
    for area in shorelines(cache)? {
        let Some(height) = excavate(&area, grid, &mut mask)? else {
            continue;
        };
        let pts = crate::geometry::ring(area.exterior());
        let indices = earcutr::earcut(pts.as_flattened(), &[], 2)?;
        for face in indices.as_chunks::<3>().0 {
            let mut tri = face.map(|i| [pts[i][0], pts[i][1], height]);
            let [a, v, c] = tri.map(glam::Vec3::from);
            if (v - a).cross(c - a).z < 0. {
                tri.swap(1, 2);
            }
            mesh.tri([r, g, b].map(|v| v as f32), tri);
        }
    }
    let mut doc = json!({"asset":{"version":"2.0","copyright":"© OpenStreetMap contributors (ODbL 1.0)"},
        "scene":0,"scenes":[{"nodes":[0]}],"nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
    let mut bin = Vec::new();
    mesh.append_solid(&mut doc, &mut bin, "Subalpine lakes");
    ensure!(!bin.is_empty(), "No lake surface in elevation grid");
    doc["materials"][0]["extras"]["waterFlow"] = json!([0., 0., 0., shelter]);
    doc["materials"][0]["pbrMetallicRoughness"]["roughnessFactor"] = json!(roughness);
    fs::write(path, glb::encode(&mut doc, &bin)?)?;
    Ok(mask)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn reversed_ways_close_but_gaps_fail() {
        assert_eq!(
            ring(vec![vec![1, 3], vec![1, 2, 3]]).unwrap(),
            vec![1, 2, 3, 1]
        );
        assert!(ring(vec![vec![1, 2], vec![3, 4]]).is_err());
    }
}
