//! Project Modelica contact shapes into the shared ENU scenery page format.
use super::surface::{EXTENT, Grid, STEP};
use crate::{
    geometry::{House, house_outline},
    interiors::Catalog,
    rules,
};
use anyhow::{Context, Result, ensure};
use glam::Vec2;
use serde::Deserialize;
use serde_json::{Value, json};
use std::{fmt::Write, fs, path::Path};

type Solid = [f32; 7];
pub(super) struct Homes {
    houses: Vec<House>,
    solids: Vec<Solid>,
}

impl Grid {
    pub(super) fn recess(&mut self, houses: &[House]) {
        let cell = self.size / EXTENT as f32;
        for h in houses {
            self.recess_house(h, cell);
        }
    }

    fn recess_house(&mut self, h: &House, cell: f32) {
        let [e, n, up] = h.origin;
        let radius = h.width.hypot(h.depth) + 2. * cell;
        let bounds = |p: f32| {
            let sample = |x: f32| ((x + self.size / 2.) / cell).clamp(0., EXTENT as f32) as usize;
            sample(p - radius)..=sample(p + radius)
        };
        let [u, v] = h.along;
        for j in bounds(-n) {
            for i in bounds(e) {
                let dx = i as f32 * cell - self.size / 2. - e;
                let dy = self.size / 2. - j as f32 * cell - n;
                let z = &mut self.z[j * STEP + i];
                *z = rules::house_bed::evaluate(
                    [
                        dx * u + dy * v,
                        dy * u - dx * v,
                        h.width,
                        h.depth,
                        cell,
                        *z,
                        up,
                    ]
                    .map(f64::from),
                )[0] as f32;
            }
        }
    }
}

impl House {
    fn spawn(&self, id: &str, label: &str, offset: f32) -> Value {
        let [e, n, up] = self.origin;
        let [u, v] = self.along;
        let [east, north, altitude, heading] =
            rules::house_spawn::evaluate([e, n, up, u, v, offset].map(f64::from));
        json!({"id":id,"label":label,"heading":heading,"positionENU":[east,north,altitude],"suggest":[{"any":["Multirotor"]}]})
    }
}

#[derive(Deserialize)]
struct Building {
    garage: Option<super::garage::Frame>,
    base: f32,
    height: f32,
    outline: Vec<[f32; 2]>,
    holes: Vec<Vec<[f32; 2]>>,
}

fn edges(ring: &[[f32; 2]]) -> impl Iterator<Item = (Vec2, Vec2)> {
    ring.iter()
        .zip(ring.iter().cycle().skip(1))
        .map(|(&p, &q)| (Vec2::from_array(p), Vec2::from_array(q)))
}

impl Building {
    fn occupant(&mut self, houses: &[House]) -> Option<usize> {
        if self.outline.len() != 4 || !self.holes.is_empty() {
            return None;
        }
        house_outline(&mut self.outline);
        let center = self
            .outline
            .iter()
            .map(|&p| Vec2::from_array(p))
            .sum::<Vec2>()
            / 4.;
        houses.iter().position(|h| {
            let [x, y, _] = h.point(h.width / 2., h.depth / 2., 0.);
            center.distance(Vec2::new(x, y)) < 0.05
        })
    }

    fn closed(&self, rows: &mut Vec<Solid>) {
        let rings = || std::iter::once(&self.outline).chain(&self.holes);
        let Some((a, b)) =
            edges(&self.outline).max_by(|(a, b), (c, d)| a.distance(*b).total_cmp(&c.distance(*d)))
        else {
            return;
        };
        let dir = (b - a).normalize_or_zero();
        let yaw = dir.to_angle();
        let depth = |p: Vec2| dir.perp_dot(p - a);
        let (lo, hi) = edges(&self.outline)
            .map(|(p, _)| depth(p))
            .fold((0f32, 0f32), |(lo, hi), p| (lo.min(p), hi.max(p)));
        if hi <= lo || self.height <= 0. {
            return;
        }
        // Rasterize concavities and courtyards in the longest edge frame.
        let rectangular = self.outline.len() == 4
            && self.holes.is_empty()
            && edges(&self.outline)
                .all(|(p, _)| (depth(p) - lo).abs().min((depth(p) - hi).abs()) < 0.01);
        let n = if rectangular {
            1
        } else {
            ((hi - lo) / 0.8).ceil() as usize
        };
        let stride = (hi - lo) / n as f32;
        for j in 0..n {
            let y = lo + (j as f32 + 0.5) * stride;
            let mut hits = Vec::new();
            let crossings = rings()
                .flat_map(|r| edges(r))
                .filter(|&(p, q)| (depth(p) > y) != (depth(q) > y));
            for (p, q) in crossings {
                let t = (y - depth(p)) / (depth(q) - depth(p));
                hits.push(dir.dot(p.lerp(q, t) - a));
            }
            hits.sort_by(f32::total_cmp);
            for &[left, right] in hits
                .as_chunks::<2>()
                .0
                .iter()
                .filter(|[left, right]| right > left)
            {
                let p = a + dir * ((left + right) * 0.5) + dir.perp() * y;
                rows.push([
                    p.x,
                    p.y,
                    self.base + self.height / 2.,
                    (right - left) / 2.,
                    stride / 2.,
                    self.height / 2.,
                    yaw,
                ]);
            }
        }
    }
}

pub(super) fn export(
    houses: &[House],
    trees: &[[f32; 5]],
    source: &Path,
    dir: &Path,
    mut rows: Vec<Solid>,
) -> Result<()> {
    let buildings: Vec<Building> = serde_json::from_slice(&fs::read(source)?)?;
    let mut roofs = vec![0.; houses.len()];
    for mut building in buildings {
        if building.garage.is_some() {
            continue;
        }
        if let Some(id) = building.occupant(houses) {
            roofs[id] = building.base + building.height - houses[id].origin[2];
        } else {
            building.closed(&mut rows);
        }
    }
    let catalog = Catalog::new();
    for (h, roof) in houses.iter().zip(roofs) {
        h.solids(&catalog, roof, &mut rows);
    }
    export_trees(trees, dir, rows)
}

pub(super) fn export_trees(trees: &[[f32; 5]], dir: &Path, mut rows: Vec<Solid>) -> Result<()> {
    for &[x, y, base, radius, height] in trees {
        let section = |i: usize| {
            rules::tree_solid::evaluate([radius.into(), height.into(), i as f64]).map(|v| v as f32)
        };
        for i in 1..=section(1)[0] as usize {
            let [_, z, r, d] = section(i);
            rows.push([x, y, base + z, r, r, d, 0.]);
        }
    }
    ensure!(
        rows.iter()
            .all(|s| s.iter().all(|x| x.is_finite()) && s[3..6].iter().all(|&x| x > 0.)),
        "Invalid scenery solid"
    );
    fs::write(dir.join("solids.json"), serde_json::to_vec(&rows)?)?;
    Ok(())
}

impl Homes {
    pub(super) fn read(dir: &Path) -> Result<Self> {
        Ok(Self {
            houses: serde_json::from_slice(&fs::read(dir.join("houses.json"))?)?,
            solids: serde_json::from_slice(
                &fs::read(dir.join("solids.json")).context("Re-export survey scenery")?,
            )?,
        })
    }
    pub(super) fn spawns(&self) -> Vec<Value> {
        let dist = |h: &House| h.origin[0].hypot(h.origin[1]);
        let mut spawns = self
            .houses
            .iter()
            .min_by(|a, b| dist(a).total_cmp(&dist(b)))
            .map(|h| {
                vec![
                    h.spawn("door", "Open door", h.door),
                    h.spawn("window", "Open window", h.window),
                ]
            })
            .unwrap_or_default();
        if let Some(h) = self
            .houses
            .iter()
            .filter(|h| h.storeys > 1)
            .min_by(|a, b| dist(a).total_cmp(&dist(b)))
        {
            spawns.push(h.spawn("stairs", "Two-storey house", h.door));
        }
        spawns
    }
    pub(super) fn obstacles(&self, x: usize, z: usize, size: f32) -> Vec<Solid> {
        let side = 1 << crate::ground::MAX_LEVEL;
        let tile = |v: f32| (((v / size + 0.5) * side as f32) as usize).min(side - 1);
        self.solids
            .iter()
            .filter(|s| tile(s[0]) == x && tile(-s[1]) == z)
            .copied()
            .collect()
    }
    pub(super) fn shelters(&self) -> impl Iterator<Item = [f32; 8]> {
        self.houses.iter().map(|h| {
            let [x, y, z] = h.origin;
            let [u, v] = h.along;
            [x, y, z, u, v, h.width, h.depth, h.ceiling()]
        })
    }
    pub(super) fn terrain(&self) -> String {
        let mut data = format!(
            "  constant Integer count={};\n  constant Real homes[count,8]=",
            self.houses.len()
        );
        if self.houses.is_empty() {
            return data + "zeros(0,8);\n";
        }
        data.push('[');
        for (i, [x, y, z, u, v, w, d, h]) in self.shelters().enumerate() {
            if i > 0 {
                data.push_str(";\n");
            }
            write!(data, "{x},{y},{z},{u},{v},{w},{d},{h}").unwrap();
        }
        data + "] ;\n"
    }
}
