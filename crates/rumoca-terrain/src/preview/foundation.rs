//! Close only the gaps between horizontal walls and the exported terrain triangles.
use super::{
    Region, Tile,
    surface::{EXTENT, Grid},
};
use crate::{
    geometry::{WALL_DROP, house_outline},
    ground::MAX_LEVEL,
    mesh::Mesh,
};
use anyhow::{Result, ensure};
use glam::{Vec2, Vec3};
use serde::Deserialize;
use serde_json::Value;
use std::{fs, path::Path};

type Ring = Vec<[f32; 2]>;

#[derive(Deserialize)]
struct Part {
    outline: Ring,
    holes: Vec<Ring>,
}
#[derive(Deserialize)]
struct Bridge {
    ground: Vec<Part>,
}
#[derive(Deserialize)]
struct Footprint {
    garage: Option<super::garage::Frame>,
    skybridge: Option<Bridge>,
    cell: [usize; 2],
    base: f32,
    outline: Ring,
    holes: Vec<Ring>,
}

pub(super) struct Aprons {
    buildings: Vec<Footprint>,
}

impl Aprons {
    pub(super) fn read(region: &Region, dir: &Path) -> Result<Self> {
        let bytes = fs::read(dir.join(&region.footprints))?;
        let footprints: Vec<Footprint> = serde_json::from_slice(&bytes)?;
        let mut buildings = Vec::new();
        for b in footprints {
            if b.garage.is_some() {
                continue;
            }
            if let Some(link) = b.skybridge {
                buildings.extend(link.ground.into_iter().map(|g| Footprint {
                    cell: b.cell,
                    base: b.base,
                    outline: g.outline,
                    holes: g.holes,
                    garage: None,
                    skybridge: None,
                }));
            } else {
                buildings.push(b);
            }
        }
        for b in &mut buildings {
            if b.holes.is_empty() {
                house_outline(&mut b.outline);
            }
            orient(&mut b.outline, false);
            for ring in &mut b.holes {
                orient(ring, true);
            }
        }
        Ok(Self { buildings })
    }

    pub(super) fn append(
        &self,
        tile: &Tile,
        grid: &Grid,
        doc: &mut Value,
        bin: &mut Vec<u8>,
    ) -> Result<()> {
        let mut mesh = Mesh::default();
        let step = grid.size / EXTENT as f32;
        let ground = |p: Vec2| grid.at(p.x, -p.y);
        let mut cuts = Vec::new();
        for b in &self.buildings {
            if b.cell.map(|v| v >> (MAX_LEVEL - tile.level)) != [tile.x, tile.y] {
                continue;
            }
            ensure!(
                doc["meshes"][0]["primitives"].is_array(),
                "Missing building mesh"
            );
            let mut draw = |face| mesh.tri([0.22, 0.20, 0.17], face);
            let rings = std::iter::once(&b.outline).chain(&b.holes);
            for (a, c) in rings.flat_map(|r| r.iter().zip(r.iter().cycle().skip(1))) {
                let edge = [*a, *c].map(Vec2::from_array);
                footing(edge, b.base - WALL_DROP, step, ground, &mut cuts, &mut draw);
            }
        }
        mesh.append_solid(doc, bin, "Foundation");
        Ok(())
    }
}

// In east/north coordinates the wall's exterior lies to the right.
fn orient(ring: &mut Ring, inner: bool) {
    let Some(&first) = ring.first() else { return };
    let p = Vec2::from_array(first);
    let area: f32 = ring
        .array_windows()
        .map(|&pair| {
            let [a, b] = pair.map(Vec2::from_array);
            (a - p).perp_dot(b - p)
        })
        .sum();
    if (area < 0.) != inner {
        ring.reverse();
    }
}

// Each mesh triangle is planar. Split where the wall meets grid columns,
// rows or NW-SE diagonals (constant east + north), then clip at the wall.
fn footing(
    [a, b]: [Vec2; 2],
    top: f32,
    step: f32,
    ground: impl Fn(Vec2) -> f32,
    cuts: &mut Vec<f32>,
    draw: &mut impl FnMut([[f32; 3]; 3]),
) {
    cuts.clear();
    cuts.extend([0., 1.]);
    for axis in [Vec2::X, Vec2::Y, Vec2::ONE] {
        let (u, v) = (a.dot(axis) / step, b.dot(axis) / step);
        for k in (u.min(v).floor() as i32 + 1)..u.max(v).ceil() as i32 {
            cuts.push((k as f32 - u) / (v - u));
        }
    }
    cuts.sort_unstable_by(f32::total_cmp);
    cuts.dedup();
    let point = |&t: &f32| {
        let p = a.lerp(b, t);
        // A small overlap absorbs rounding between separately exported meshes.
        p.extend(ground(p) - 0.015)
    };
    let mut last = point(&0.);
    for next in cuts[1..].iter().map(point) {
        clip(last, next, top, draw);
        last = next;
    }
}

fn clip(a: Vec3, b: Vec3, top: f32, draw: &mut impl FnMut([[f32; 3]; 3])) {
    let upper = |p: Vec3| p.truncate().extend(top);
    let cross = || upper(a.lerp(b, (top - a.z) / (b.z - a.z)));
    match (a.z < top, b.z < top) {
        (true, true) => {
            draw([a, b, upper(b)].map(|p| p.to_array()));
            draw([a, upper(b), upper(a)].map(|p| p.to_array()));
        }
        (true, false) => draw([a, cross(), upper(a)].map(|p| p.to_array())),
        (false, true) => draw([cross(), b, upper(b)].map(|p| p.to_array())),
        (false, false) => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn both_building_levels_close_a_dip_between_coarse_samples() -> Result<()> {
        use crate::preview::surface::STEP;
        let mut grid = Grid {
            size: EXTENT as f32,
            z: vec![200.; STEP * STEP],
        };
        grid.z[STEP * STEP / 2 + 1] = 198.;
        let aprons = Aprons {
            buildings: vec![Footprint {
                cell: [4, 4],
                base: 200.,
                outline: vec![[0., -2.], [2., -2.], [2., 0.], [0., 0.]],
                holes: Vec::new(),
                garage: None,
                skybridge: None,
            }],
        };
        let render = |level, x| -> Result<Vec<u8>> {
            let tile = Tile {
                level,
                x,
                y: x,
                ground: String::new(),
                texture: String::new(),
                buildings: None,
            };
            let mut doc = serde_json::json!({"meshes":[{"primitives":[]}]});
            let mut bin = Vec::new();
            aprons.append(&tile, &grid, &mut doc, &mut bin)?;
            Ok(bin)
        };
        let high = render(3, 4)?;
        assert!(!high.is_empty());
        assert_eq!(high, render(2, 2)?);
        Ok(())
    }

    #[test]
    fn clips_a_downhill_gap_between_two_buried_corners() {
        let edge = [Vec2::new(0.1, 0.5), Vec2::new(0.9, 0.5)];
        let ground = |p: Vec2| 200. + (p.x + p.y - 1.).abs();
        let draw = || {
            let mut faces = Vec::new();
            footing(edge, 200.2, 1., ground, &mut Vec::new(), &mut |t| {
                faces.push(t)
            });
            faces
        };
        let faces = draw();
        assert_eq!(faces, draw());
        assert_eq!(faces.len(), 2);
        assert!((faces[0][0][0] - 0.285).abs() < 1e-4);
        assert!((faces[1][1][0] - 0.715).abs() < 1e-4);
        for triangle in &faces {
            let [a, b, c] = triangle.map(Vec3::from_array);
            assert!((b - a).cross(c - a).y < 0.);
        }
        for p in faces.into_iter().flatten().map(Vec3::from_array) {
            assert!(p.z <= 200.2);
            if p.z < 200.2 {
                assert_eq!(p.x, 0.5);
                assert_eq!(p.z, ground(p.truncate()) - 0.015);
            }
        }
    }

    #[test]
    fn courtyard_faces_inward_regardless_of_input_winding() {
        let mut ring = vec![[2., 3.], [5., 3.], [5., 6.], [2., 6.]];
        let exterior = ring.clone();
        orient(&mut ring, true);
        assert_eq!(ring[0], [2., 6.]);
        orient(&mut ring, true);
        assert_eq!(ring[0], [2., 6.]);
        orient(&mut ring, false);
        assert_eq!(ring, exterior);
    }
}
