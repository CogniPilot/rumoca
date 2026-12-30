//! Derive a continuous survey-wide land cover field before cutting any tile.
//! A colour with little usable information borrows from progressively wider
//! surroundings. No pixels from the source photo are projected on near ground.

mod mesh;

use super::{Region, inpaint, streets, trees, vehicles::Vehicle};
use crate::{
    ground::{CELLS, MAX_LEVEL, TEXTURE},
    materials::{self, Finish},
    patch::{MATERIALS, files},
    rules::{ground_buffer, ground_context, ground_island, ground_lot},
};
use anyhow::{Result, ensure};
use glam::{Vec2, Vec3};
use image::ImageFormat;
use serde::Deserialize;
use std::{fs, path::Path, sync::OnceLock};

// Reduce 3x3 source pixels to ~0.9 m. One continuous lattice supplies both
// sides of each tile edge, even when an occluder crosses a four-tile corner.
const BLOCK: usize = 3;
const WIDTH: usize = TEXTURE / BLOCK;
const EXTENT: usize = WIDTH << MAX_LEVEL;
const CELLS_PER_TILE: usize = CELLS * 2;
const SIDE: usize = (CELLS_PER_TILE << MAX_LEVEL) + 1;

fn evidence([r, g, b]: [u8; 3]) -> Vec3 {
    static RGB: OnceLock<Vec<Vec3>> = OnceLock::new();
    let table = RGB.get_or_init(|| {
        (0..1usize << 18)
            .map(|i| {
                let p = [12, 6, 0].map(|shift| (((i >> shift) & 63) * 4 + 2) as f64);
                let [v, c, w] = crate::rules::ground_cover::evaluate(p);
                Vec3::new(v as f32, c as f32, 1.) * w as f32
            })
            .collect()
    });
    let q = |x: u8| usize::from(x >> 2);
    table[(q(r) << 12) | (q(g) << 6) | q(b)]
}

struct Survey(Vec<Vec3>);
pub(super) struct Cover(Vec<Vec2>);

impl Cover {
    pub(super) fn read(
        region: &Region,
        dir: &Path,
        size: f32,
        vehicles: &[Vehicle],
        records: &[[f32; 5]],
    ) -> Result<Self> {
        let mut data = vec![Vec3::ZERO; EXTENT * EXTENT];
        for tile in region.tiles.iter().filter(|t| t.level == MAX_LEVEL) {
            let bytes = fs::read(dir.join(&tile.texture))?;
            let mut image =
                image::load_from_memory_with_format(&bytes, ImageFormat::Jpeg)?.into_rgb8();
            ensure!(
                image.dimensions() == (TEXTURE as u32, TEXTURE as u32),
                "Unexpected aerial tile size"
            );
            inpaint::erase(tile, size, &mut image, vehicles);
            for (x, y, px) in image.enumerate_pixels() {
                let i = tile.x * WIDTH + x as usize / BLOCK;
                let j = tile.y * WIDTH + y as usize / BLOCK;
                data[j * EXTENT + i] += evidence(px.0);
            }
        }
        let mut masks = Masks::new(size);
        for walk in [true, false] {
            for (a, b, width) in streets::centerlines(region, dir, walk)? {
                masks.road(a, b, width, walk);
            }
        }
        let houses: Vec<House> = serde_json::from_slice(&fs::read(dir.join(&region.footprints))?)?;
        for h in houses {
            masks.house(h);
        }
        for &[x, z, _, radius, _] in records {
            masks.tree(Vec2::new(x, z), radius);
        }
        for vehicle in vehicles {
            masks.parking(vehicle);
        }
        Ok(Survey(data).finish(&masks))
    }
}

impl Survey {
    fn mean(&self, [i, j]: [usize; 2], r: usize) -> Vec3 {
        let span = |k: usize| k.saturating_sub(r)..(k + r).min(EXTENT);
        let cols = span(i);
        let rows = span(j);
        let n = (cols.len() * rows.len() * BLOCK * BLOCK) as f32;
        let mut sum = Vec3::ZERO;
        for y in rows {
            let row = &self.0[y * EXTENT..][cols.clone()];
            sum += row.iter().copied().sum::<Vec3>();
        }
        sum / n
    }

    fn material(&self, p: [usize; 2], mask: Mask) -> u8 {
        let [a, b, c] = [1, 3, 7].map(|radius| self.mean(p, radius));
        let [surface] = ground_context::evaluate([
            a.x.into(),
            a.y.into(),
            a.z.into(),
            b.x.into(),
            b.y.into(),
            b.z.into(),
            c.x.into(),
            c.y.into(),
            c.z.into(),
            (mask == Mask::Lawn).into(),
            (mask == Mask::Parking).into(),
        ]);
        surface as u8
    }

    fn finish(self, masks: &Masks) -> Cover {
        let mut labels: Vec<_> = masks
            .values
            .iter()
            .enumerate()
            .map(|(i, &mask)| {
                let p = [i % SIDE, i / SIDE].map(|k| k * WIDTH / CELLS_PER_TILE);
                self.material(p, mask)
            })
            .collect();
        drop(self);
        retain_lots(&mut labels, &masks.values, SIDE, masks.step);
        clean(&mut labels, &masks.values, SIDE, masks.step);
        Cover(
            (0..labels.len())
                .map(|i| blend(&labels, i, SIDE, masks.values[i]))
                .collect(),
        )
    }
}

#[derive(Deserialize)]
struct House {
    height: f32,
    outline: Vec<[f32; 2]>,
}

#[derive(Clone, Copy, PartialEq)]
enum Mask {
    Survey,
    Lawn,
    Parking,
}

struct Masks {
    step: f32,
    values: Vec<Mask>,
}

impl Masks {
    fn new(size: f32) -> Self {
        Self {
            step: size / (SIDE - 1) as f32,
            values: vec![Mask::Survey; SIDE * SIDE],
        }
    }

    fn stamp(&mut self, lo: Vec2, hi: Vec2, mask: Mask, inside: impl Fn(Vec2) -> bool) {
        let mid = (SIDE - 1) as f32 * 0.5;
        let index = |p: Vec2| p / self.step + mid;
        let lo = index(lo).ceil().as_ivec2();
        let hi = index(hi).floor().as_ivec2();
        let cols = lo.x.max(0)..=hi.x.min(SIDE as i32 - 1);
        let rows = lo.y.max(0)..=hi.y.min(SIDE as i32 - 1);
        for (x, y) in rows.flat_map(|y| cols.clone().map(move |x| (x, y))) {
            let p = (Vec2::new(x as f32, y as f32) - mid) * self.step;
            if inside(p) {
                self.values[y as usize * SIDE + x as usize] = mask;
            }
        }
    }

    fn road(&mut self, a: Vec2, b: Vec2, width: f32, walk: bool) {
        let footway = if walk {
            streets::dimensions().walk_width
        } else {
            0.
        };
        let [r, ..] =
            ground_buffer::evaluate([width.into(), footway.into(), 0., 0., 0., 0., 0., 0., 0.]);
        let r = r as f32;
        let d = b - a;
        self.stamp(a.min(b) - r, a.max(b) + r, Mask::Lawn, |p| {
            let t = ((p - a).dot(d) / d.length_squared()).clamp(0., 1.);
            p.distance_squared(a + t * d) <= r * r
        });
    }

    fn house(&mut self, h: House) {
        let mut lo = Vec2::splat(f32::INFINITY);
        let mut hi = -lo;
        for [east, north] in h.outline {
            let p = Vec2::new(east, -north);
            lo = lo.min(p);
            hi = hi.max(p);
        }
        if !lo.is_finite() {
            return;
        }
        let size = hi - lo;
        let [_, pad, ..] = ground_buffer::evaluate([
            0.,
            0.,
            h.height.into(),
            size.x.into(),
            size.y.into(),
            0.,
            0.,
            0.,
            0.,
        ]);
        if pad > 0. {
            self.stamp(lo - pad as f32, hi + pad as f32, Mask::Lawn, |_| true);
        }
    }

    fn tree(&mut self, p: Vec2, crown: f32) {
        let [_, _, r, ..] = ground_buffer::evaluate([0., 0., 0., 0., 0., crown.into(), 0., 0., 0.]);
        let r = r as f32;
        self.stamp(p - r, p + r, Mask::Lawn, |q| q.distance_squared(p) <= r * r);
    }

    fn parking(&mut self, v: &Vehicle) {
        let [.., width, depth] = ground_buffer::evaluate([
            0.,
            0.,
            0.,
            0.,
            0.,
            0.,
            v.bus.into(),
            v.length.into(),
            v.curb.into(),
        ]);
        if width <= 0. {
            return;
        }
        let (p, d) = (v.position(), v.axis());
        let r = width.hypot(depth) as f32;
        self.stamp(p - r, p + r, Mask::Parking, |q| {
            let offset = q - p;
            offset.dot(d).abs() <= depth as f32 && offset.perp_dot(d).abs() <= width as f32
        });
    }
}

// Open the union of the two types of paving. A strip of shadow leading
// into a large lot otherwise survives a connected-area test indefinitely.
fn retain_lots(labels: &mut [u8], masks: &[Mask], side: usize, step: f32) {
    let [radius] = ground_lot::evaluate([step.into()]);
    let r = radius.floor() as usize;
    let axis = 0..=2 * r;
    let disk: Vec<_> = axis
        .clone()
        .flat_map(|y| axis.clone().map(move |x| (x, y)))
        .filter(|&(x, y)| x.abs_diff(r).pow(2) + y.abs_diff(r).pow(2) <= (radius * radius) as usize)
        .map(|(x, y)| y * side + x)
        .collect();
    let mut keep = vec![false; labels.len()];
    let rows = 0..side.saturating_sub(2 * r);
    for i in rows
        .clone()
        .flat_map(|y| rows.clone().map(move |x| y * side + x))
    {
        if labels[i + r * (side + 1)] == 0 || disk.iter().any(|&d| labels[i + d] == 0) {
            continue;
        }
        for &d in &disk {
            keep[i + d] = true;
        }
    }
    for (i, label) in labels.iter_mut().enumerate() {
        if !keep[i] && masks[i] != Mask::Parking {
            *label = 0;
        }
    }
}

// Four-connected components are global to the region. A tile edge cannot
// split a large car park into multiple apparent islands.
fn clean(labels: &mut [u8], masks: &[Mask], side: usize, step: f32) {
    let mut seen = vec![false; labels.len()];
    let mut component = Vec::new();
    let mut result = labels.to_vec();
    for (i, &label) in labels.iter().enumerate() {
        if label == 0 || seen[i] {
            continue;
        }
        component.clear();
        component.push(i);
        seen[i] = true;
        let mut boundary = [0usize; 3];
        let mut at = 0;
        let mut parking = false;
        while let Some(&j) = component.get(at) {
            parking |= masks[j] == Mask::Parking;
            visit(j, labels, side, &mut component, &mut seen, &mut boundary);
            at += 1;
        }
        let [new] = ground_island::evaluate([
            label.into(),
            component.len() as f64 * f64::from(step).powi(2),
            boundary.iter().sum::<usize>() as f64 * f64::from(step),
            boundary[0] as f64,
            boundary[2] as f64,
            parking.into(),
        ]);
        for &j in &component {
            result[j] = new as u8;
        }
    }
    labels.copy_from_slice(&result);
}

fn visit(
    j: usize,
    labels: &[u8],
    side: usize,
    component: &mut Vec<usize>,
    seen: &mut [bool],
    boundary: &mut [usize; 3],
) {
    let (x, y) = (j % side, j / side);
    for (allowed, k) in [
        (x > 0, j.saturating_sub(1)),
        (x + 1 < side, j + 1),
        (y > 0, j.saturating_sub(side)),
        (y + 1 < side, j + side),
    ] {
        if !allowed {
            continue;
        }
        if labels[k] != labels[j] {
            boundary[labels[k] as usize] += 1;
        } else if !std::mem::replace(&mut seen[k], true) {
            component.push(k);
        }
    }
}

fn blend(labels: &[u8], i: usize, side: usize, mask: Mask) -> Vec2 {
    crate::patch::blend(labels, i, side, mask == Mask::Parking)
}

pub(super) fn textures(output: &Path) -> Result<()> {
    let lawn = include_bytes!("../../assets/lawn.jpg");
    let [normal, roughness] = trees::detail_maps(lawn)?;
    let maps = [
        [lawn.to_vec(), normal, roughness],
        materials::maps(Finish::Concrete),
        materials::maps(Finish::Asphalt),
    ];
    for ((_, stem, _), set) in MATERIALS.into_iter().zip(maps) {
        for (file, bytes) in files(stem).into_iter().zip(set) {
            fs::write(output.join(file), bytes)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shadows_connected_to_a_lot_are_not_a_second_driveway() {
        let mut labels = [0u8; 48 * 48];
        let mut masks = [Mask::Survey; 48 * 48];
        for y in 4..40 {
            labels[y * 48 + 3..y * 48 + 23].fill(2);
        }
        for y in 19..23 {
            labels[y * 48 + 23..y * 48 + 46].fill(2);
        }
        masks[20 * 48 + 45] = Mask::Parking;
        retain_lots(&mut labels, &masks, 48, 1.);
        clean(&mut labels, &masks, 48, 1.);
        assert_eq!(labels[20 * 48 + 16], 2);
        assert_eq!(labels[20 * 48 + 34], 0);
        assert_eq!(labels[20 * 48 + 45], 2);
    }

    #[test]
    fn buffered_house_tree_and_road_verges_yield_to_actual_parking_only() {
        let mut m = Masks::new((SIDE - 1) as f32);
        let index = |x: i32, z: i32| {
            ((SIDE as i32 / 2 + z) as usize) * SIDE + (SIDE as i32 / 2 + x) as usize
        };
        m.road(Vec2::new(-28., 0.), Vec2::new(28., 0.), 4.3, true);
        assert!(m.values[index(0, 7)] == Mask::Lawn);
        assert!(m.values[index(0, 10)] == Mask::Survey);
        m.tree(Vec2::new(0., 30.), 3.);
        assert!(m.values[index(2, 30)] == Mask::Lawn);
        m.house(House {
            height: 6.,
            outline: vec![[-6., 25.], [6., 25.], [6., 33.], [-6., 33.]],
        });
        assert!(m.values[index(12, -26)] == Mask::Lawn);
        let mut car = Vehicle {
            x: 0.,
            z: 0.,
            yaw: 0.,
            curb: true,
            bus: false,
            length: 4.35,
            color: [0.; 3],
            confidence: 1.,
        };
        m.parking(&car);
        assert!(m.values[index(0, 0)] == Mask::Lawn);
        car.curb = false;
        m.parking(&car);
        assert!(m.values[index(0, 3)] == Mask::Parking);
    }

    #[test]
    fn small_paving_islands_take_their_surrounding_material_except_at_parked_cars() {
        let mut labels = [0u8; 25 * 25];
        let mut masks = [Mask::Survey; 25 * 25];
        for y in 2..22 {
            labels[y * 25 + 2..y * 25 + 17].fill(2);
        }
        labels[4 * 25 + 6] = 1;
        labels[4 * 25 + 19] = 1;
        labels[7 * 25 + 22] = 2;
        masks[7 * 25 + 22] = Mask::Parking;
        clean(&mut labels, &masks, 25, 1.);
        assert_eq!(labels[4 * 25 + 6], 2);
        assert_eq!(labels[4 * 25 + 19], 0);
        assert_eq!(labels[7 * 25 + 22], 2);
        assert!(blend(&labels, 7 * 25 + 22, 25, Mask::Parking).max_element() < 0.);
        assert!(blend(&labels, 4 * 25 + 19, 25, Mask::Survey).x > 0.);
    }
    #[test]
    fn treat_saturated_objects_as_missing_evidence() {
        assert!(evidence([150, 60, 165]).z < 0.01);
        assert!(evidence([22, 21, 30]).z < 0.01);
        assert!(evidence([84, 111, 54]).x > 0.8);
        assert!(evidence([192, 190, 181]).y > 0.9);
        assert!(evidence([100, 100, 100]).x < 0.05);
    }
    #[test]
    fn lawn_surrounding_an_unknown_patch_survives_at_a_corner() {
        let mut c = Survey(vec![evidence([100, 125, 73]) * 9.; EXTENT * EXTENT]);
        let m = EXTENT / 2;
        for row in m - 2..m + 2 {
            c.0[row * EXTENT + m - 2..row * EXTENT + m + 2].fill(evidence([178, 54, 205]));
        }
        assert_eq!(c.material([m, m], Mask::Survey), 0);
        assert_eq!(c.material([0, EXTENT], Mask::Survey), 0);
    }
}
