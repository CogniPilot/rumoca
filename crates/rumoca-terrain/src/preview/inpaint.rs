//! Remove the photographed roof and shadow under each instanced vehicle.

use super::{
    Tile,
    vehicles::{Vehicle, pavement},
};
use glam::{Vec2, Vec3};
use image::RgbImage;

struct Stamp {
    center: Vec2,
    axis: Vec2,
    half: Vec2,
    meters: f32,
    bounds: [u32; 4],
}

impl Stamp {
    fn distance(&self, x: u32, y: u32) -> f32 {
        let p = (Vec2::new(x as f32, y as f32) - self.center) * self.meters;
        let local = Vec2::new(self.axis.dot(p), self.axis.perp_dot(p));
        (local.abs() - self.half).max_element()
    }

    // Resample near the median of neutral neighboring pavement, excluding
    // adjacent roofs, bright markings and turf at the end of a parking bay.
    fn estimate(&self, image: &RgbImage) -> Vec<[u8; 3]> {
        let [x0, y0, x1, y1] = self.bounds;
        let mut colors = Vec::new();
        for y in y0..y1 {
            for x in x0..x1 {
                let rgb = image.get_pixel(x, y).0;
                let c = Vec3::from_array(rgb.map(f32::from));
                let road = pavement(c) && c.max_element() - c.min_element() < 18.;
                colors.extend(((0.6..2.5).contains(&self.distance(x, y)) && road).then_some(rgb));
            }
        }
        if !colors.is_empty() {
            let mid = colors.len() / 2;
            let median = colors.select_nth_unstable_by_key(mid, |c| c[1]).1[1];
            colors.retain(|c| c[1].abs_diff(median) <= 6);
        }
        colors
    }

    fn apply(&self, image: &mut RgbImage, colors: &[[u8; 3]]) {
        let [x0, y0, x1, y1] = self.bounds;
        for y in y0..y1 {
            for x in x0..x1 {
                let pixel = &mut image.get_pixel_mut(x, y).0;
                let id = x.wrapping_mul(0x9e3779b1) ^ y.wrapping_mul(0x85ebca77);
                let fill = colors[id as usize % colors.len()];
                let shadow =
                    (f32::from(fill[1]) - f32::from(pixel[1]) - 25.).clamp(0., 50.) * 0.018;
                let weight = ((0.85 + shadow - self.distance(x, y)) / 0.55).clamp(0., 1.);
                let rgb = Vec3::from_array(pixel.map(f32::from));
                *pixel = rgb
                    .lerp(Vec3::from_array(fill.map(f32::from)), weight)
                    .round()
                    .to_array()
                    .map(|c| c as u8);
            }
        }
    }
}

/// Coordinates are survey metres. Include vehicles centered on neighboring tiles.
pub(super) fn erase(tile: &Tile, size: f32, image: &mut RgbImage, vehicles: &[Vehicle]) {
    let width = image.width() as f32;
    let meters = size / ((1usize << tile.level) as f32 * width);
    let origin = Vec2::new(tile.x as f32, tile.y as f32) * width;
    let mut work = Vec::new();
    for v in vehicles {
        let center = (v.position() + size * 0.5) / meters - origin - 0.5;
        let half = Vec2::new(v.length * 0.5 + 0.35, if v.bus { 1.25 } else { 0.925 });
        let radius = (half.length() + 3.2) / meters;
        let [x0, y0] = (center - radius).floor().max(Vec2::ZERO).to_array();
        let [x1, y1] = (center + radius).ceil().min(Vec2::splat(width)).to_array();
        if x1 <= x0 || y1 <= y0 {
            continue;
        }
        let stamp = Stamp {
            center,
            axis: v.axis(),
            half,
            meters,
            bounds: [x0, y0, x1, y1].map(|x| x as u32),
        };
        let colors = stamp.estimate(image);
        if !colors.is_empty() {
            work.push((stamp, colors));
        }
    }
    for (stamp, colors) in work {
        stamp.apply(image, &colors);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use image::Rgb;
    use std::f32::consts::FRAC_PI_2;

    #[test]
    fn a_rotated_vehicle_crossing_a_tile_edge_is_erased_on_both_sides() {
        let car = Vehicle {
            x: -0.25,
            z: -4.,
            yaw: FRAC_PI_2,
            length: 4.35,
            bus: false,
            curb: false,
            color: [0.5; 3],
            confidence: 0.9,
        };
        let road = Rgb([94, 96, 99]);
        for x in 0..2 {
            let tile = Tile {
                level: 1,
                x,
                y: 0,
                ground: String::new(),
                texture: String::new(),
                buildings: None,
            };
            let mut photo = RgbImage::from_fn(32, 32, |i, j| {
                let on_car = (23..39).contains(&(x * 32 + i as usize)) && (13..19).contains(&j);
                [road, Rgb([190, 32, 28])][usize::from(on_car)]
            });
            let curb = Rgb([57, 155, 49]);
            photo.put_pixel(20, 3, curb);
            erase(&tile, 16., &mut photo, std::slice::from_ref(&car));
            assert_eq!(*photo.get_pixel(20, 3), curb);
            assert_eq!(photo.pixels().filter(|&&c| c != road).count(), 1);
        }
    }
}
