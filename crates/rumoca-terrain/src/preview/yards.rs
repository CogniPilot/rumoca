//! Small residential approaches inferred from the same facades and curb lines
//! as the two adjoining meshes. These are visual estimates of private frontage.
use super::{
    Region, Tile, streets,
    surface::Grid,
    trees,
    vehicles::{Vehicle, pavement},
};
use crate::{
    geometry,
    ground::{CELLS, MAX_LEVEL},
    mesh::Mesh,
    rules::{driveway_home, driveway_layout, yard_layout, yard_path, yard_planting},
};
use anyhow::{Result, ensure};
use glam::{Vec2, Vec3};
use serde::Deserialize;
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::{fs, path::Path};

type Road = (Vec2, Vec2, f32);
type Bounds = (Vec2, Vec2);
type Color = [f32; 3];
const FLIP: Vec2 = Vec2::new(1., -1.);

#[derive(Deserialize)]
struct House {
    id: String,
    cell: [usize; 2],
    outline: Vec<[f32; 2]>,
    base: f32,
    height: f32,
    rise: f32,
}

struct Yard {
    cell: [usize; 2],
    door: Vec2,
    curb: Vec2,
    half: f32,
    base: f32,
    seed: [u8; 8],
}

pub(super) struct Yards {
    step: f32,
    lots: Vec<Yard>,
    drives: Vec<Drive>,
}

struct Drive {
    cell: [usize; 2],
    from: Vec2,
    to: Vec2,
}

fn bounds(points: impl Iterator<Item = Vec2>, pad: f32) -> Bounds {
    let large = Vec2::splat(f32::INFINITY);
    let (min, max) = points.fold((large, -large), |(lo, hi), p| (lo.min(p), hi.max(p)));
    (min - pad, max + pad)
}

fn project(p: Vec2, (a, b, _): Road) -> Vec2 {
    let axis = b - a;
    a + axis * ((p - a).dot(axis) / axis.length_squared()).clamp(0., 1.)
}

fn nearest(p: Vec2, roads: &[Road]) -> Option<usize> {
    let d = |i: usize| project(p, roads[i]).distance_squared(p);
    (0..roads.len()).min_by(|&i, &j| d(i).total_cmp(&d(j)))
}

// Enclose the whole strip and check the other roads in every direction.
fn zone(a: Vec2, b: Vec2, half: f32, roads: &[Road], index: usize) -> Option<Bounds> {
    let mid = a.midpoint(b);
    let radius = (0.5 * a.distance(b)).hypot(half) + 0.15;
    if roads.iter().enumerate().any(|(i, &r)| {
        i != index
            && project(mid, r).distance_squared(mid)
                < (radius + r.2 + streets::dimensions().walk_width).powi(2)
    }) {
        return None;
    }
    let d = (b - a).normalize().perp() * half;
    Some(bounds([a - d, a + d, b - d, b + d].into_iter(), 0.05))
}

fn vacant(zone: Bounds, owner: usize, obstacles: &[Bounds]) -> bool {
    !obstacles
        .iter()
        .enumerate()
        .any(|(i, &(lo, hi))| i != owner && zone.0.cmple(hi).all() && lo.cmple(zone.1).all())
}

impl Yards {
    pub(super) fn read(
        region: &Region,
        dir: &Path,
        records: &[[f32; 5]],
        vehicles: &[Vehicle],
    ) -> Result<Self> {
        let [west, _, east, _] = region.site.bounds;
        let size = ((east - west) * region.scale) as f32;
        let step = size / (CELLS << MAX_LEVEL) as f32;
        let mut houses: Vec<House> =
            serde_json::from_slice(&fs::read(dir.join(&region.footprints))?)?;
        let mut occupied = Vec::new();
        for house in &mut houses {
            geometry::house_outline(&mut house.outline);
            occupied.push(bounds(
                house.outline.iter().copied().map(Vec2::from_array),
                0.35,
            ));
        }
        for &[x, y, _, r, _] in records {
            let p = Vec2::new(x, y);
            let d = trees::stem_clearance(r) + 0.12;
            occupied.push((p - d, p + d));
        }
        let first_car = occupied.len();
        for car in vehicles {
            let p = car.position() * FLIP;
            let facing = car.axis() * FLIP;
            let d = facing * (0.5 * car.length);
            let w = facing.perp() * if car.bus { 1.4 } else { 1.08 };
            occupied.push(bounds(
                [p + d - w, p + d + w, p - d + w, p - d - w].into_iter(),
                0.10,
            ));
        }
        // Centerlines are supplied in viewer X,Z. Work in east/north until
        // Mesh converts a triangle to glTF.
        let convert = |(a, b, w): Road| (a * FLIP, b * FLIP, w);
        let mut roads: Vec<_> = streets::curbs(region, dir)?
            .into_iter()
            .map(convert)
            .collect();
        let frontage = roads.len();
        roads.extend(
            streets::centerlines(region, dir, false)?
                .into_iter()
                .map(convert),
        );
        let mut lots = Vec::new();
        let mut homes = Vec::new();
        for (i, h) in houses.into_iter().enumerate() {
            let (lo, hi) = occupied[i];
            if driveway_home::evaluate([h.height.into(), (hi - lo).max_element().into()])[0] > 0. {
                homes.push((lo.midpoint(hi), h.cell));
            }
            if let Some(yard) = h.layout(i, &roads, frontage, &mut occupied) {
                lots.push(yard);
            }
        }
        let mut drives = Vec::new();
        for (i, car) in vehicles.iter().enumerate() {
            let Some((drive, space)) = Drive::new(car, &homes, &roads, frontage) else {
                continue;
            };
            if vacant(space, first_car + i, &occupied) && drive.paved(region, dir, size)? {
                occupied.push(space);
                drives.push(drive);
            }
        }
        Ok(Self { step, lots, drives })
    }

    pub(super) fn append(
        &self,
        tile: &Tile,
        grid: &Grid,
        doc: &mut Value,
        bin: &mut Vec<u8>,
    ) -> Result<()> {
        if tile.level != MAX_LEVEL {
            return Ok(());
        }
        let mut mesh = Mesh::default();
        for d in self.drives.iter().filter(|d| d.cell == [tile.x, tile.y]) {
            let rise = (grid.at(d.from.x, -d.from.y) - grid.at(d.to.x, -d.to.y)).abs();
            let grade = rise / d.from.distance(d.to);
            let [.., draw] = driveway_layout::evaluate([0., 0., 0., 0., 0., 0., grade.into()]);
            if draw > 0. {
                approach(
                    &mut mesh,
                    grid,
                    self.step,
                    [d.from, d.to],
                    1.35,
                    0.018,
                    [0.24, 0.235, 0.22],
                );
            }
        }
        for yard in self.lots.iter().filter(|y| y.cell == [tile.x, tile.y]) {
            ensure!(
                doc["meshes"][0]["primitives"].is_array(),
                "Missing house mesh"
            );
            yard.draw(&mut mesh, grid, self.step);
        }
        mesh.append_solid(doc, bin, "Residential approaches");
        Ok(())
    }
}

impl House {
    fn layout(
        mut self,
        owner: usize,
        roads: &[Road],
        frontage: usize,
        occupied: &mut Vec<Bounds>,
    ) -> Option<Yard> {
        if self.id.contains(":edge:") {
            return None;
        }
        let first = Vec2::from(*self.outline.first()?);
        let mut sum = 0.;
        let mut center = Vec2::ZERO;
        for &pair in self.outline.array_windows() {
            let [a, b] = pair.map(|p| Vec2::from(p) - first);
            let area = a.perp_dot(b);
            sum += area;
            center += (a + b) * area;
        }
        if sum.abs() <= f32::EPSILON {
            return None;
        }
        center = first + center / (3. * sum);
        if sum < 0. {
            self.outline.reverse();
        }
        let index = nearest(center, &roads[..frontage])?;
        let road = roads[index];
        let (step, normal, room) =
            geometry::front_step(&self.outline, project(center, road).to_array())?;
        let door = Vec2::from(step);
        let q = project(door, road);
        let direction = (q - door).try_normalize()?;
        let curb = q - direction * (road.2 + streets::dimensions().walk_width);
        let run = (curb - door).dot(direction);
        let clearance = self
            .outline
            .iter()
            .map(|&p| (door - Vec2::from(p)).dot(direction))
            .fold(f32::MAX, f32::min);
        let [eligible, half_width] = yard_layout::evaluate(
            [
                0.5 * sum.abs(),
                self.height,
                self.rise,
                self.outline.len() as f32,
                run,
                direction.dot(Vec2::from(normal)),
                room,
                clearance,
                q.distance(road.0).min(q.distance(road.1)),
            ]
            .map(f64::from),
        );
        if eligible < 1. {
            return None;
        }
        let seed = Sha256::digest(self.id.as_bytes());
        for half in [half_width as f32, 0.70] {
            let Some(zone) = zone(door, curb, half, roads, index) else {
                continue;
            };
            if !vacant(zone, owner, occupied) {
                continue;
            }
            occupied.push(zone);
            return Some(Yard {
                cell: self.cell,
                door,
                curb,
                half,
                base: self.base,
                seed: seed[..8].try_into().unwrap(),
            });
        }
        None
    }
}

impl Drive {
    fn new(
        car: &Vehicle,
        homes: &[(Vec2, [usize; 2])],
        roads: &[Road],
        frontage: usize,
    ) -> Option<(Self, Bounds)> {
        if car.curb || car.bus {
            return None;
        }
        let p = car.position() * FLIP;
        let index = nearest(p, &roads[..frontage])?;
        let road = roads[index];
        let q = project(p, road);
        let axis = (q - p).try_normalize()?;
        let heading = car.axis() * FLIP;
        let &(center, cell) = homes
            .iter()
            .min_by(|(a, _), (b, _)| a.distance_squared(p).total_cmp(&b.distance_squared(p)))?;
        let to = q - axis * (road.2 + streets::dimensions().walk_width);
        let [bumper, _, eligible, ..] = driveway_layout::evaluate(
            [
                heading.dot(axis).abs(),
                car.length,
                (to - p).dot(axis),
                q.distance(road.0).min(q.distance(road.1)),
                center.distance(p),
                0.,
                0.,
            ]
            .map(f64::from),
        );
        let from = p + axis * bumper as f32;
        if eligible < 1. {
            return None;
        }
        Some((Self { cell, from, to }, zone(from, to, 1.35, roads, index)?))
    }

    // A parked car by itself is insufficient evidence of an approach. Require
    // neutral paving in at least six of nine samples ahead of the bumper.
    fn paved(&self, region: &Region, dir: &Path, size: f32) -> Result<bool> {
        let tiles = (1 << MAX_LEVEL) as f32;
        let uv = |p: Vec2| (p * FLIP / size + 0.5) * tiles;
        let cell = uv(self.from.midpoint(self.to)).floor();
        let Some(tile) = region
            .tiles
            .iter()
            .find(|t| t.level == MAX_LEVEL && t.x == cell.x as usize && t.y == cell.y as usize)
        else {
            return Ok(false);
        };
        let photo = image::load_from_memory(&fs::read(dir.join(&tile.texture))?)?.to_rgb8();
        let side = (self.to - self.from).normalize().perp();
        let mut hits = 0;
        for i in 0..9 {
            let p =
                self.from.lerp(self.to, [0.18, 0.5, 0.82][i / 3]) + side * [-0.74, 0., 0.74][i % 3];
            let pixel = (uv(p) - cell) * photo.width() as f32;
            if pixel.min_element() < 0. || pixel.max_element() >= photo.width() as f32 {
                continue;
            }
            let c = photo
                .get_pixel(pixel.x as u32, pixel.y as u32)
                .0
                .map(f32::from);
            hits += usize::from(pavement(Vec3::from_array(c)));
        }
        let [_, _, _, paved, _] = driveway_layout::evaluate([0., 0., 0., 0., 0., hits as f64, 0.]);
        Ok(paved > 0.)
    }
}

fn approach(
    mesh: &mut Mesh,
    grid: &Grid,
    step: f32,
    [start, end]: [Vec2; 2],
    half: f32,
    h: f32,
    color: Color,
) {
    let side = (end - start).normalize().perp() * half;
    let lift = streets::dimensions().curb_height + streets::dimensions().pavement_height;
    let edge = |p: Vec2, z: f32| [p - side, p + side].map(|q| q.extend(z));
    let [a, b] = edge(start, h);
    let [c, d] = edge(end, lift);
    let low = |p: Vec3| p.truncate().extend(-0.01);
    let mut slab = |face: [Vec3; 4], color| {
        streets::partition(&face, step, &|p| grid.at(p.x, -p.y), &mut |t| {
            mesh.tri(color, t.map(|v| v.to_array()))
        })
    };
    slab([a, c, d, b], color);
    slab([low(a), low(c), c, a], [0.23, 0.22, 0.2]);
    slab([low(d), low(b), b, d], [0.23, 0.22, 0.2]);
}

impl Yard {
    fn draw(&self, mesh: &mut Mesh, grid: &Grid, step: f32) {
        let ground = |p: Vec2| grid.at(p.x, -p.y);
        let rise = self.base + 0.02 - ground(self.door);
        let (axis, run) = (self.curb - self.door).normalize_and_length();
        let grade = (ground(self.door) - ground(self.curb)).abs() / run;
        let [draw, lift, step_up, mailbox, hedge, count] = yard_path::evaluate(
            [
                self.half,
                rise,
                grade,
                self.seed[0] as f32,
                self.seed[1] as f32,
            ]
            .map(f64::from),
        );
        if draw < 1. {
            return;
        }
        let side = axis.perp();
        approach(
            mesh,
            grid,
            step,
            [self.door, self.curb],
            0.54,
            lift as f32,
            [0.46, 0.43, 0.37],
        );
        if step_up > 0. {
            let first = self.door + axis * 0.18;
            block(
                mesh,
                first,
                axis,
                [0.18, 0.64],
                [ground(first) - 0.08, self.base - 0.135],
                [0.43, 0.41, 0.37],
            );
        }
        if mailbox > 0. {
            let p = self.curb - axis * 0.68 + side * 1.08;
            let h = ground(p);
            block(
                mesh,
                p,
                axis,
                [0.07, 0.07],
                [h - 0.15, h + 0.93],
                [0.21, 0.14, 0.08],
            );
            block(
                mesh,
                p,
                axis,
                [0.23, 0.14],
                [h + 0.92, h + 1.14],
                [0.055, 0.072, 0.082],
            );
        }
        if hedge > 0. {
            self.hedge(mesh, grid, axis, count as usize);
        }
    }

    fn hedge(&self, mesh: &mut Mesh, grid: &Grid, axis: Vec2, n: usize) {
        let length = (self.half - 1.4) / n as f32;
        let edge = self.curb - axis * 1.04;
        let planting = |seed: u8| {
            yard_planting::evaluate([self.seed[2].into(), seed.into()]).map(|v| v as f32)
        };
        let [r, g, b, ..] = planting(0);
        let color = [r, g, b];
        let section = |start: f32, i: usize| {
            let p = edge + axis.perp() * (start + length * i as f32);
            let [.., depth, height, skew] =
                planting(self.seed[(i + usize::from(start > 0.) * 4) % 8]);
            let d = axis * depth;
            let h = grid.at(p.x, -p.y);
            let top = h + height;
            [
                (p + d * 0.77).extend(h - 0.25),
                (p + d).extend(top - 0.19),
                (p + axis * skew).extend(top),
                (p - d).extend(top - 0.12),
                (p - d * 0.77).extend(h - 0.25),
            ]
            .map(|v| v.to_array())
        };
        for start in [-self.half, 1.4] {
            let mut a = section(start, 0);
            for i in 1..=n {
                let b = section(start, i);
                hedge_strip(mesh, color, a, b);
                a = b;
            }
            let b = section(start, 0);
            for i in 1..4 {
                mesh.tri(color, [b[0], b[i], b[i + 1]]);
                mesh.tri(color, [a[0], a[i + 1], a[i]]);
            }
        }
    }
}

fn hedge_strip(mesh: &mut Mesh, color: Color, a: [[f32; 3]; 5], b: [[f32; 3]; 5]) {
    for (i, shade) in [0.78, 1.1, 1., 0.71].into_iter().enumerate() {
        mesh.tri(color.map(|c| c * shade), [a[i], b[i], b[i + 1]]);
        mesh.tri(color.map(|c| c * shade * 0.92), [a[i], b[i + 1], a[i + 1]]);
    }
}

fn block(
    mesh: &mut Mesh,
    center: Vec2,
    axis: Vec2,
    [d, w]: [f32; 2],
    [min, max]: [f32; 2],
    rgb: Color,
) {
    let (x, y) = (axis * d, axis.perp() * w);
    let row = |z| {
        [
            center - x - y,
            center + x - y,
            center + x + y,
            center - x + y,
        ]
        .map(|p| p.extend(z).to_array())
    };
    let (a, b) = (row(min), row(max));
    for i in 0..4 {
        let j = (i + 1) % 4;
        mesh.tri(rgb, [a[i], a[j], b[j]]);
        mesh.tri(rgb, [a[i], b[j], b[i]]);
    }
    mesh.tri(rgb, [b[0], b[1], b[2]]);
    mesh.tri(rgb, [b[0], b[2], b[3]]);
}

#[cfg(test)]
mod tests {
    use super::*;

    fn home() -> House {
        House {
            id: "front".into(),
            cell: [2, 3],
            base: 200.,
            height: 6.,
            rise: 1.2,
            outline: vec![[0., 0.], [13., 0.], [13., 9.], [0., 9.]],
        }
    }

    const STREET: Road = (Vec2::new(-30., -12.), Vec2::new(30., -12.), 4.3);

    #[test]
    fn path_meets_the_real_door_bay_and_stops_at_the_sidewalk() {
        let mut occupied = vec![];
        let lot = home()
            .layout(usize::MAX, &[STREET], 1, &mut occupied)
            .unwrap();
        // Four bays. Entry is in bay three.
        assert_eq!(lot.door, Vec2::new(8.125, -0.62));
        assert_eq!(lot.curb.x, lot.door.x);
        assert!((lot.curb.y + 12. - STREET.2 - streets::dimensions().walk_width).abs() < 0.0001);
        assert!(
            home()
                .layout(usize::MAX, &[STREET], 1, &mut occupied)
                .is_none()
        );
    }

    #[test]
    fn a_driveway_leaves_the_bumper_and_sidewalk_clear() {
        let mut car = Vehicle {
            x: -2.5,
            z: 0.,
            yaw: 0.,
            length: 4.5,
            bus: false,
            curb: false,
            color: [0.3; 3],
            confidence: 1.,
        };
        let homes = [(Vec2::new(6.5, 4.5), [2, 3])];
        let route = |vehicle: &Vehicle| Drive::new(vehicle, &homes, &[STREET], 1);
        let (d, _) = route(&car).unwrap();
        assert!(d.from.y < -car.length * 0.5);
        assert!((d.to.y - STREET.0.y - STREET.2 - streets::dimensions().walk_width).abs() < 0.0001);
        car.curb = true;
        assert!(route(&car).is_none());
        car.curb = false;
        car.yaw = std::f32::consts::FRAC_PI_2;
        assert!(route(&car).is_none());
    }

    #[test]
    fn obstacles_reduce_frontage_or_veto_the_walk() {
        let mut obstacle = vec![(Vec2::new(9.7, -5.), Vec2::new(10., -4.))];
        let lot = home()
            .layout(usize::MAX, &[STREET], 1, &mut obstacle)
            .unwrap();
        assert!(lot.half < 1.);
        obstacle[0].0.x = 8.;
        obstacle.truncate(1);
        assert!(
            home()
                .layout(usize::MAX, &[STREET], 1, &mut obstacle)
                .is_none()
        );
        let crossing = (Vec2::new(1., -4.), Vec2::new(11., -4.), 2.0);
        assert!(
            home()
                .layout(0, &[STREET, crossing], 1, &mut Vec::new())
                .is_none()
        );
    }
}
