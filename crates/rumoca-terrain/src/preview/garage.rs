//! Project a surveyed parking structure into the same ENU frame for rendering,
//! contact, terrain recess and driving spawn.
use super::{
    surface::{EXTENT, Grid, STEP},
    vehicles::Vehicle,
};
pub(super) use crate::geometry::garage::Frame;
use crate::{
    geometry::garage::{Plan, Scene},
    mesh::encode,
    rules::garage_footing,
};
use anyhow::Result;
use glam::{DVec2, DVec3};
use serde::Deserialize;
use serde_json::json;
use std::{fs, path::Path};

#[derive(Deserialize)]
struct Feature {
    garage: Option<Frame>,
}

impl Frame {
    fn fit(self, grid: &Grid) -> Result<Plan> {
        let mut plan = self.plan()?;
        let p = self.point(-plan.entry_length, plan.entry, 0.);
        plan.road = f64::from(grid.at(p.x as f32, -p.y as f32)) - p.z;
        Ok(plan)
    }
}
impl Plan {
    fn footing(&self, point: DVec2, terrain: f64, pad: f64) -> [f64; 2] {
        let f = &self.frame;
        let d = point - DVec3::from_array(f.origin).truncate();
        let u = DVec2::from_array(f.along);
        garage_footing::evaluate([
            u.dot(d),
            u.perp_dot(d),
            f.length,
            f.span,
            self.entry,
            self.entry_length,
            self.entry_width,
            self.road,
            terrain - f.origin[2],
            pad,
        ])
    }

    fn recess(&self, grid: &mut Grid, trees: &mut Vec<[f32; 5]>, vehicles: &mut Vec<Vehicle>) {
        let step = f64::from(grid.size) / EXTENT as f64;
        let f = &self.frame;
        let center = f.point(f.length / 2., f.span / 2., 0.);
        let radius = f.length.hypot(f.span) / 2. + self.entry_length + 2. * step;
        let range = |x: f64| {
            let sample = |p: f64| (p / step + EXTENT as f64 / 2.).clamp(0., EXTENT as f64) as usize;
            sample(x - radius)..=sample(x + radius)
        };
        for row in range(-center.y) {
            for col in range(center.x) {
                let i = row * STEP + col;
                let p = DVec2::new(
                    col as f64 - EXTENT as f64 / 2.,
                    EXTENT as f64 / 2. - row as f64,
                ) * step;
                let [_, ground] = self.footing(p, grid.z[i].into(), step);
                grid.z[i] = (f.origin[2] + ground) as f32;
            }
        }
        let free = |x: f32, y: f32, r: f32| {
            self.footing(DVec2::new(x.into(), y.into()), 0., r.into())[0] <= 0.
        };
        trees.retain(|&[e, n, _, r, _]| free(e, n, r));
        vehicles.retain(|v| free(v.x, -v.z, v.length / 2.));
    }
}

impl Scene {
    fn write(&self, output: &Path) -> Result<()> {
        let mut doc = json!({"asset":{"version":"2.0"},"scene":0,
            "scenes":[{"nodes":[0],"extras":{"roomLights":self.lights,"roomShelter":1}}],
            "nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
        let mut bytes = Vec::new();
        self.append(&mut doc, &mut bytes);
        fs::write(output.join("garage.glb"), encode(&mut doc, &bytes)?)?;
        fs::write(output.join("decks.json"), serde_json::to_vec(&self.decks)?)?;
        fs::write(
            output.join("garage-spawns.json"),
            serde_json::to_vec(&self.starts)?,
        )?;
        Ok(())
    }
}

pub(super) fn export(
    source: &Path,
    output: &Path,
    grid: &mut Grid,
    trees: &mut Vec<[f32; 5]>,
    vehicles: &mut Vec<Vehicle>,
) -> Result<Vec<[f32; 7]>> {
    let footprints: Vec<Feature> = serde_json::from_slice(&fs::read(source)?)?;
    let mut frames = footprints.into_iter().filter_map(|f| f.garage).peekable();
    if frames.peek().is_none() {
        return Ok(vec![]);
    }
    let mut scene = Scene::default();
    for frame in frames {
        let plan = frame.fit(grid)?;
        plan.recess(grid, trees, vehicles);
        plan.draw(&mut scene);
    }
    scene.write(output)?;
    Ok(scene.obstacles)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn garage_lamps_attach_to_decks_and_turns_are_supported() -> Result<()> {
        for (length, span, height) in [(48., 26., 5.9), (86., 35., 15.5), (110., 52., 24.)] {
            let frame = Frame {
                origin: [0.; 3],
                along: [1., 0.],
                length,
                span,
                height,
                road: 0.,
            };
            let plan = frame.plan()?;
            let mut scene = Scene::default();
            frame.render(&mut scene, true)?;
            assert_eq!(scene.lights.len(), 5 * (2 * plan.levels as usize - 1));
            for [x, y, z, ..] in scene.lights {
                let seated =
                    scene
                        .decks
                        .iter()
                        .any(|&[e, n, h, _, _, half, width, grade, thickness]| {
                            (x - e).abs() < half
                                && (y - n).abs() < width
                                && (h + (x - e) * grade - thickness - (z + 0.12)).abs() < 0.003
                        });
                assert!(seated, "Missing ceiling at {x}, {y}, {z}");
            }
            let mut contacts = Vec::new();
            frame.obstacles(&mut contacts)?;
            for end in [0.32, length - 0.32] {
                let mut posts: Vec<_> = contacts
                    .iter()
                    .filter(|b| (f64::from(b[0]) - end).abs() < 0.01 && b[5] > 1.2 && b[2] < 2.)
                    .map(|b| f64::from(b[1]))
                    .collect();
                posts.sort_by(f64::total_cmp);
                assert!(posts.len() >= 4);
                assert!(posts.array_windows().all(|[a, b]| b - a <= 8.11));
                assert!(
                    posts
                        .iter()
                        .all(|y| (y - plan.entry).abs() > plan.entry_width / 2. + 0.27)
                );
            }
        }
        Ok(())
    }

    #[test]
    fn garage_ramp_joins_both_levels_and_the_street() -> Result<()> {
        let mut grid = Grid {
            size: 1024.,
            z: vec![162.6; STEP * STEP],
        };
        let frame = Frame {
            origin: [-282.6, 230.6, 162.5],
            along: [0., 1.],
            length: 85.6,
            span: 35.2,
            height: 18.7,
            road: 0.,
        };
        let plan = frame.fit(&grid)?;
        assert_eq!(plan.levels, 6.);
        let mut scene = Scene::default();
        plan.draw(&mut scene);
        let [e, n, h, heading] = scene.starts[0];
        assert!((e + 294.2).abs() < 1e-6 && (n - 234.2).abs() < 1e-6);
        assert_eq!([h, heading], [162.5, 0.]);
        assert_eq!(scene.decks.len(), 35);
        assert_eq!(scene.lights.len(), 55);
        let mut level = 162.5;
        for slab in scene.decks.iter().filter(|d| d[7] > 0.) {
            assert!((slab[2] - slab[5] * slab[7] - level).abs() < 1e-6);
            level = slab[2] + slab[5] * slab[7];
        }
        assert!((level - 181.2).abs() < 1e-6);
        let approach = &scene.decks[5];
        assert!((approach[2] - approach[5] * approach[7] - 162.6).abs() < 1e-5);
        assert!((approach[2] + approach[5] * approach[7] - h).abs() < 1e-6);
        let mut trees = vec![[-294., 230., 162., 2., 10.], [0., 0., 162., 2., 10.]];
        plan.recess(&mut grid, &mut trees, &mut Vec::new());
        assert_eq!(trees.len(), 1);
        assert!(grid.at(e as f32, -n as f32) < h as f32);
        assert_eq!(grid.at(0., 0.), 162.6);
        Ok(())
    }
}
