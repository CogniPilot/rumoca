//! Wabash surface and John T. Myers pedestrian bridge. The survey anchors
//! below are ENU metres relative to the Tapawingo survey, heights NAVD88.

use super::{
    Region,
    surface::{EXTENT, Grid, STEP},
};
use crate::{
    materials::Finish,
    mesh::{Mesh, encode},
    rules,
    sites::{self, TAPAWINGO},
};
use anyhow::{Result, ensure};
use geo::{BooleanOps, BoundingRect, Intersects, Point, Polygon, Rect};
use glam::{Vec2, Vec3};
use serde::Deserialize;
use serde_json::json;
use std::{fs, path::Path};

mod approach;
mod extension;
pub(crate) mod mapped;
pub(super) use extension::extend;

type Solid = [f32; 7];

#[derive(Deserialize)]
struct Water {
    triangles: Vec<[[f64; 2]; 3]>,
}

// The original top-down shoreline mesh cuts out every crossing. Stitch its
// boundary vertices below the elevated decks, in the source's Purdue frame.
const OPENINGS: &[&[[f64; 2]]] = &[
    &[
        [3523.28, 1358.93],
        [3700.29, 1355.6],
        [3702.98, 1387.37],
        [3524.77, 1390.57],
    ],
    &[
        [3479.97, 759.86],
        [3600.66, 701.95],
        [3610.27, 721.72],
        [3578.7, 736.94],
        [3572.43, 735.43],
        [3568.96, 730.32],
        [3485.37, 770.58],
    ],
    &[
        [3421.76, 641.53],
        [3520.16, 596.98],
        [3554.55, 587.55],
        [3561.03, 603.98],
        [3530.11, 611.31],
        [3429.55, 656.66],
    ],
    &[
        [3411.1, 621.27],
        [3506.15, 563.83],
        [3544.23, 561.39],
        [3419.4, 637.05],
    ],
    &[
        [3400.32, 600.37],
        [3515.22, 553.67],
        [3536.91, 542.78],
        [3544.23, 561.39],
        [3506.15, 563.83],
        [3403.06, 605.73],
    ],
];

// Local fit to class-9 returns of the Tippecanoe 2018 Indiana GIO survey.
fn water(north: f32, ground: f32) -> [f32; 11] {
    rules::river_channel::evaluate([north.into(), 156.14, 0.000135, ground.into()])
        .map(|x| x as f32)
}

fn lower_bed(grid: &mut Grid, polygon: &Polygon) {
    let Some(rect) = polygon.bounding_rect() else {
        return;
    };
    let sample = |x: f64| {
        ((x / f64::from(grid.size) + 0.5) * EXTENT as f64).clamp(0., EXTENT as f64) as usize
    };
    let meters = |i: usize| (i as f64 / EXTENT as f64 - 0.5) * f64::from(grid.size);
    for row in sample(-rect.max().y)..=sample(-rect.min().y) {
        let north = -meters(row);
        for col in sample(rect.min().x)..=sample(rect.max().x) {
            if polygon.intersects(&Point::new(meters(col), north)) {
                let ground = &mut grid.z[row * STEP + col];
                *ground = water(north as f32, *ground)[1];
            }
        }
    }
}

fn channel(grid: &mut Grid, trees: &mut Vec<[f32; 5]>) -> Result<Mesh> {
    let mut source: Water = sites::read_gzip(&TAPAWINGO, "openstreetmap-water.json.gz")?;
    for ring in OPENINGS {
        let indices = earcutr::earcut(ring.as_flattened(), &[], 2)?;
        source.triangles.extend(
            indices
                .as_chunks::<3>()
                .0
                .iter()
                .map(|face| face.map(|i| ring[i])),
        );
    }
    let half = f64::from(grid.size) * 0.5;
    let bounds = Rect::new([-half; 2], [half; 2]).to_polygon();
    let [_, _, r, g, b, ..] = water(0., 0.);
    let mut mesh = Mesh::default();
    for points in source.triangles {
        let pts = points.map(|p| {
            let [x, y] = sites::lafayette(p);
            TAPAWINGO.local(x, y).map(f64::from)
        });
        let tri = Polygon::new(pts.to_vec().into(), vec![]);
        if !tri.intersects(&bounds) {
            continue;
        }
        for piece in tri.intersection(&bounds) {
            // A clipped triangle is convex, so a fan covers it exactly.
            lower_bed(grid, &piece);
            // Use the identical bank boundary for the surface and inferred stems.
            if let Some(bounds) = piece.bounding_rect() {
                trees.retain(|&[x, y, ..]| {
                    let root = Point::new(f64::from(x), f64::from(y));
                    !bounds.intersects(&root) || !piece.intersects(&root)
                });
            }
            surface_piece(&mut mesh, &piece, [r, g, b]);
        }
    }
    Ok(mesh)
}

fn surface_piece(mesh: &mut Mesh, piece: &Polygon, color: [f32; 3]) {
    let pts = crate::geometry::ring(piece.exterior());
    let origin = Vec2::from_array(pts[0]);
    for &[a, b] in pts[1..].array_windows() {
        surface_triangle(
            mesh,
            [origin, Vec2::from_array(a), Vec2::from_array(b)],
            color,
        );
    }
}

fn surface_triangle(mesh: &mut Mesh, mut face: [Vec2; 3], color: [f32; 3]) {
    let [origin, a, b] = face;
    if (a - origin).perp_dot(b - origin) < 0. {
        face.swap(1, 2);
    }
    mesh.tri(color, face.map(|v| v.extend(water(v.y, 0.)[0]).to_array()));
}

// Class 17 deck at x=-254, -153, -52 m. The centreline rises 1.3 m.
fn station(index: usize) -> (Vec3, usize) {
    let [e, n, z, count] = rules::river_station::evaluate([
        -254.,
        127.4,
        -52.,
        29.2,
        166.96,
        168.41,
        167.32,
        index as f64,
    ]);
    (Vec3::new(e as f32, n as f32, z as f32), count as usize)
}

const FINISH: [[f32; 3]; 5] = [
    [0.24, 0.228, 0.211],
    [0.40, 0.223, 0.151],
    [0.53, 0.48, 0.397],
    [0.045, 0.062, 0.065],
    [0.87, 0.79, 0.61],
];

struct Crossing {
    mesh: Mesh,
    pavers: Mesh,
    hardware: Mesh,
    solids: Vec<Solid>,
    decks: Vec<[f64; 9]>,
}

impl Default for Crossing {
    fn default() -> Self {
        let along = (station(1).0 - station(0).0)
            .truncate()
            .normalize()
            .to_array();
        Self::oriented(along)
    }
}

impl Crossing {
    fn oriented(along: [f32; 2]) -> Self {
        Self {
            mesh: Mesh::oriented(Finish::Concrete, along),
            pavers: Mesh::oriented(Finish::Pavers, along),
            hardware: Mesh::finished(Finish::Coating),
            solids: vec![],
            decks: vec![],
        }
    }
}

impl Crossing {
    fn bay(&mut self, index: usize) {
        let (a, count) = station(index);
        let (b, _) = station(index + 1);
        let normal = (station(count).0 - station(0).0)
            .truncate()
            .normalize()
            .perp()
            .extend(0.);
        self.section(
            index,
            count,
            [a, b],
            [normal; 2],
            9.55,
            water(a.midpoint(b).y, 0.)[0],
        );
    }

    fn section(
        &mut self,
        index: usize,
        count: usize,
        [a, b]: [Vec3; 2],
        across: [Vec3; 2],
        half: f32,
        bed: f32,
    ) {
        let run = b - a;
        let dir = run.truncate().normalize();
        let span = run.truncate().length();
        let center = a.midpoint(b);
        let member = |part: usize, side: f32| {
            rules::river_member::evaluate(
                [
                    part as f32,
                    index as f32,
                    count as f32,
                    side,
                    span,
                    half,
                    center.z,
                    bed,
                ]
                .map(f64::from),
            )
            .map(|x| x as f32)
        };
        let parts = 1..=member(1, 0.)[0] as usize;
        for (part, side) in parts.flat_map(|i| [-1., 0., 1.].map(|dir| (i, dir))) {
            let [
                _,
                material,
                x,
                y,
                z,
                length,
                width,
                height,
                solid,
                top,
                depth,
            ] = member(part, side);
            if material <= 0. {
                continue;
            }
            let pos = center + run * (x / span) + dir.perp().extend(0.) * y + Vec3::Z * z;
            let size = Vec3::new(length, width, height) * 0.5;
            let color = FINISH[material as usize - 1];
            let batch = match material as usize {
                2 => &mut self.pavers,
                4 | 5 => &mut self.hardware,
                _ => &mut self.mesh,
            };
            if x == 0. && length == span {
                batch.sweep(
                    color,
                    [a, b],
                    across,
                    [y - size.y, y + size.y],
                    [z - size.z, z + size.z],
                    [index == 0, index + 1 == count],
                );
            } else {
                let axes = [
                    run * (size.x / span),
                    dir.perp().extend(0.) * size.y,
                    Vec3::Z * size.z,
                ];
                batch.block(color, pos, axes);
            }
            if depth > 0. {
                self.decks.push(
                    [
                        pos.x,
                        pos.y,
                        top,
                        dir.x,
                        dir.y,
                        size.x,
                        size.y,
                        run.z / span,
                        depth,
                    ]
                    .map(f64::from),
                );
            }
            if solid > 0. {
                self.solids
                    .push([pos.x, pos.y, pos.z, size.x, size.y, size.z, dir.to_angle()]);
            }
        }
    }
}

impl Mesh {
    fn sweep(
        &mut self,
        color: [f32; 3],
        ends: [Vec3; 2],
        across: [Vec3; 2],
        [left, right]: [f32; 2],
        [low, high]: [f32; 2],
        [start, finish]: [bool; 2],
    ) {
        let [a, b] = [0, 1].map(|i| {
            let (p, across) = (ends[i], across[i]);
            [(left, low), (right, low), (right, high), (left, high)]
                .map(|(y, z)| (p + across * y + Vec3::Z * z).to_array())
        });
        let mut quad = |[u, v, w, r]: [[f32; 3]; 4]| {
            self.tri(color, [u, v, w]);
            self.tri(color, [u, w, r]);
        };
        for i in 0..4 {
            // Equal walking surfaces meet on the centreline.
            if (i == 1 && right == 0.) || (i == 3 && left == 0.) {
                continue;
            }
            let j = (i + 1) % 4;
            quad([a[i], a[j], b[j], b[i]]);
        }
        if start {
            quad([a[3], a[2], a[1], a[0]]);
        }
        if finish {
            quad(b);
        }
    }

    pub(super) fn block(&mut self, color: [f32; 3], p: Vec3, axes: [Vec3; 3]) {
        for i in 0..3 {
            let [x, y, z] = [i, (i + 1) % 3, (i + 2) % 3].map(|k| axes[k]);
            for side in [-1., 1.] {
                let c = p + z * side;
                let (a, b) = (x * side, y);
                let [u, v, w, r] =
                    [c - a - b, c + a - b, c + a + b, c - a + b].map(|v| v.to_array());
                self.tri(color, [u, v, w]);
                self.tri(color, [u, w, r]);
            }
        }
    }
}

pub(super) fn export(
    region: &Region,
    grid: &mut Grid,
    trees: &mut Vec<[f32; 5]>,
    path: &Path,
) -> Result<Vec<Solid>> {
    if region.site.name != TAPAWINGO.name {
        return Ok(Vec::new());
    }
    ensure!(
        region.site.bounds == TAPAWINGO.bounds,
        "Unexpected Wabash coordinate frame"
    );
    let mut deck = Crossing::default();
    for i in 0..station(0).1 {
        deck.bay(i);
    }
    approach::connect(&mut deck, grid, trees);
    let mut doc = json!({"asset":{"version":"2.0","copyright":"OpenStreetMap contributors (ODbL 1.0), Indiana GIO 2018"},
        "scene":0,"scenes":[{"nodes":[0]}],"nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
    let mut bin = Vec::new();
    channel(grid, trees)?.append_solid(&mut doc, &mut bin, "Wabash");
    super::trees::clear_structures(trees, grid, &deck.solids);
    ensure!(!bin.is_empty(), "Wabash polygon outside the survey");
    let [_, _, _, _, _, metal, roughness, east, north, bend, shelter] = water(0., 0.);
    doc["materials"][0]["extras"]["waterFlow"] = json!([east, north, bend, shelter]);
    let surface = &mut doc["materials"][0]["pbrMetallicRoughness"];
    surface["metallicFactor"] = json!(metal);
    surface["roughnessFactor"] = json!(roughness);
    deck.mesh
        .append_solid(&mut doc, &mut bin, "Myers pedestrian bridge");
    deck.pavers.append_solid(&mut doc, &mut bin, "Clay paving");
    deck.hardware
        .append_solid(&mut doc, &mut bin, "Painted railing");
    fs::write(path, encode(&mut doc, &bin)?)?;
    fs::write(
        path.with_file_name("river-decks.json"),
        serde_json::to_vec(&deck.decks)?,
    )?;
    Ok(deck.solids)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn channel_meets_piers_and_preserves_the_park() -> Result<()> {
        let mut grid = Grid {
            size: (TAPAWINGO.scale() * 2400.) as f32,
            z: vec![161.; STEP * STEP],
        };
        let dry = [-199.9, 250., 161., 3., 10.];
        let mut trees = vec![
            dry,
            [-122., 63., 157., 2., 11.],
            [-140.43382, 81.46167, 157., 2.5, 11.4],
        ];
        channel(&mut grid, &mut trees)?;
        assert_eq!(trees, [dry]);
        assert_eq!(grid.at(-199.9, -250.), 161.);
        assert!((155.8..156.15).contains(&grid.at(-122., -63.)));
        let count = grid.z.iter().filter(|&&h| h < 161.).count();
        assert!((10_000..50_000).contains(&count), "{count} cells");
        Ok(())
    }

    #[test]
    fn vertical_edges_have_separate_faces_on_both_sides() {
        for side in [-1., 1.] {
            let outside = |index| {
                let [_, _, _, y, _, _, width, ..] =
                    rules::river_member::evaluate([index, 0., 36., side, 6., 9.55, 168., 156.]);
                y.abs() + width / 2.
            };
            assert!(outside(3.) > 9.55 + 0.03);
            assert!(outside(12.) > outside(3.) + 0.03);
            assert!(outside(4.) > outside(6.) + 0.01);
        }
    }

    #[test]
    fn exported_tread_has_exact_shared_edges_and_only_two_capped_ends() {
        let (_, n) = station(0);
        let mut deck = Crossing::default();
        for i in 0..n {
            deck.bay(i);
        }
        let mut doc = json!({"meshes":[{"primitives":[]}]});
        let mut bin = Vec::new();
        deck.pavers.append_solid(&mut doc, &mut bin, "Bridge");
        let part = &doc["meshes"][0]["primitives"][0];
        assert!(part["attributes"]["TANGENT"].is_number());
        let mat = &doc["materials"][0];
        assert!(mat["normalTexture"]["index"].is_number());
        for kind in ["baseColorTexture", "metallicRoughnessTexture"] {
            assert!(mat["pbrMetallicRoughness"][kind]["index"].is_number());
        }
        let stride = doc["bufferViews"][0]["byteStride"].as_u64().unwrap() as usize;
        let tread = FINISH[1].map(|x| (x * 255.).round() as u8);
        let mut edges = std::collections::BTreeSet::new();
        for face in bin[..doc["bufferViews"][0]["byteLength"].as_u64().unwrap() as usize]
            .chunks_exact(3 * stride)
        {
            if face[24..27] != tread {
                continue;
            }
            // Match the exported positions byte for byte, across different face normals.
            let [a, b, c] = [0, stride, stride * 2].map(|i| &face[i..i + 12]);
            for edge in [(a, b), (b, c), (c, a)] {
                assert!(edges.insert(edge), "overlapping or reversed face");
            }
        }
        // Each half has top, bottom and outside faces per bay, plus two end caps.
        assert_eq!(edges.len(), 2 * (3 * n + 2) * 6);
        for &(a, b) in &edges {
            assert!(edges.contains(&(b, a)), "open seam");
        }
    }

    #[test]
    fn deck_is_above_the_channel_and_has_contact_at_the_bridge_spawn() {
        let (_, n) = station(0);
        let mut deck = Crossing::default();
        for i in 0..n {
            deck.bay(i);
        }
        let (p, _) = station(n / 2);
        assert!((p.z - 168.41).abs() < 0.01);
        assert!((p.z - water(p.y, 0.)[0]) > 12.);
        assert_eq!(deck.decks.len(), n);
        for (i, &[x, y, top, u, v, half, width, grade, depth]) in deck.decks.iter().enumerate() {
            // Every seam follows the rendered crown and has a finite underside.
            for (j, along) in [(i, -half), (i + 1, half)] {
                let end = station(j).0.as_dvec3();
                assert!(
                    (x + u * along - end.x).abs() < 0.001 && (y + v * along - end.y).abs() < 0.001
                );
                assert!((top + grade * along - end.z - 0.008).abs() < 0.001);
                assert!((top + grade * along - depth - end.z + 1.21).abs() < 0.001);
            }
            assert!((width - 9.55).abs() < 0.001);
        }
        let spawn = Vec2::new(-153., 80.);
        let under = deck.solids.iter().filter(|&&[x, y, _, w, d, _, yaw]| {
            let dp = spawn - Vec2::new(x, y);
            let dir = Vec2::from_angle(yaw);
            dp.dot(dir).abs() < w && dp.perp_dot(dir).abs() < d
        });
        let top = under.map(|s| s[2] + s[5]).fold(f32::NEG_INFINITY, f32::max);
        assert!((top - p.z).abs() < 0.05, "{top}");
        assert!(deck.solids.iter().any(|s| s[5] > 3. && s[2] - s[5] < 156.));
    }
}
