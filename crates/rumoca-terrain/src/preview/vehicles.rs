//! Estimate parked vehicles from the finest orthophoto tiles. Detections are
//! static preview hints, with an axis ambiguity on cars without a visible hood.
mod curbs;
mod network;

use super::Region;
use crate::ground::MAX_LEVEL;
use crate::rules::{
    vehicle_detection as detection, vehicle_pair as pair, vehicle_pixel as pixel,
    vehicle_roof as roof, vehicle_sampling as sampling,
};
use anyhow::{Result, ensure};
use glam::{Vec2, Vec3};
use image::RgbImage;
use network::Classifier;
use serde::Deserialize;
use std::{fs, path::Path};

#[derive(Clone, Debug)]
pub(super) struct Vehicle {
    pub x: f32,
    pub z: f32,
    pub yaw: f32,
    pub length: f32,
    pub bus: bool,
    pub curb: bool,
    pub color: [f32; 3],
    pub confidence: f32,
}

pub(super) struct Survey {
    pub(super) image: RgbImage,
    pub(super) meters: f32,
}

impl Survey {
    pub(super) fn read(region: &Region, dir: &Path) -> Result<Self> {
        let mut image = RgbImage::new(0, 0);
        for tile in region.tiles.iter().filter(|t| t.level == MAX_LEVEL) {
            let part = image::load_from_memory(&fs::read(dir.join(&tile.texture))?)?.into_rgb8();
            let w = part.width();
            if image.is_empty() {
                image = RgbImage::new(w << MAX_LEVEL, w << MAX_LEVEL);
            }
            ensure!(
                w == part.height() && w << MAX_LEVEL == image.width(),
                "Nonuniform imagery"
            );
            image::imageops::replace(
                &mut image,
                &part,
                (tile.x as u32 * w).into(),
                (tile.y as u32 * w).into(),
            );
        }
        let [west, _, east, _] = region.site.bounds;
        let meters = ((east - west) * region.scale) as f32 / image.width() as f32;
        ensure!(
            (0.20..=0.40).contains(&meters),
            "Expected ~30cm aerial imagery"
        );
        Ok(Self { image, meters })
    }

    fn sample(&self, p: Vec2) -> Vec3 {
        let c = self
            .image
            .get_pixel(p.x.round() as u32, p.y.round() as u32)
            .0;
        Vec3::from_array(c.map(f32::from))
    }

    pub(super) fn mask(&self, classify: impl Fn([f64; 3]) -> u8) -> Vec<u8> {
        let size = self.image.width() as usize;
        // Memoize exact RGB triplets, since a quantized lookup can change
        // the connectivity of a roof at a single threshold pixel.
        let mut tones = vec![u8::MAX; 1 << 24];
        let mut mask: Vec<_> = self
            .image
            .pixels()
            .map(|p| {
                let [r, g, b] = p.0;
                let entry = &mut tones[u32::from_be_bytes([0, r, g, b]) as usize];
                if *entry == u8::MAX {
                    *entry = classify(p.0.map(f64::from));
                }
                *entry
            })
            .collect();
        for row in mask.chunks_exact_mut(size) {
            row[0] = 0;
            row[size - 1] = 0;
        }
        mask[..size].fill(0);
        mask[size * (size - 1)..].fill(0);
        mask
    }

    fn candidates(&self, buildings: Vec<Footprint>) -> Vec<Roof> {
        let size = self.image.width() as usize;
        let mut mask = self.mask(|rgb| pixel::evaluate(rgb)[0] as u8);
        let [min, max, ..] = sampling::evaluate([0., 0.]);
        for b in buildings {
            b.clear(&mut mask, size, self.meters);
        }
        let mut group = Vec::new();
        let mut hits = Vec::new();
        for i in 0..mask.len() {
            if mask[i] == 0 {
                continue;
            }
            let tone = flood(&mut mask, size, i, &mut group);
            if !(min as usize..=max as usize).contains(&group.len()) {
                continue;
            }
            if let Some(roof) = Roof::fit(&group, size, tone, self.meters) {
                hits.push(roof);
            }
        }
        hits
    }
}

#[derive(Deserialize)]
struct Footprint {
    outline: Vec<[f32; 2]>,
}

impl Footprint {
    // Remove roof clutter before grouping, retaining courtyards between wings.
    fn clear(self, mask: &mut [u8], size: usize, meters: f32) {
        let points: Vec<_> = self
            .outline
            .iter()
            .map(|&[x, y]| Vec2::new(x, -y) / meters + size as f32 * 0.5)
            .collect();
        let min = points.iter().map(|p| p.y).fold(f32::INFINITY, f32::min);
        let max = points.iter().map(|p| p.y).fold(0., f32::max);
        let mut edges = Vec::new();
        for row in min as usize..size.min(max.ceil() as usize) {
            let y = row as f32 + 0.5;
            edges.clear();
            edges.extend(
                points
                    .iter()
                    .zip(points.iter().cycle().skip(1))
                    .filter(|(a, b)| (a.y > y) != (b.y > y))
                    .map(|(a, b)| a.x + (y - a.y) * (b.x - a.x) / (b.y - a.y)),
            );
            edges.sort_by(f32::total_cmp);
            for &[lo, hi] in edges.as_chunks::<2>().0 {
                let start = (lo as usize).min(size);
                let end = (hi.ceil() as usize).min(size);
                mask[row * size + start..row * size + end].fill(0);
            }
        }
    }
}

pub(super) fn flood(mask: &mut [u8], size: usize, i: usize, group: &mut Vec<usize>) -> u8 {
    let tone = std::mem::take(&mut mask[i]);
    group.clear();
    group.push(i);
    let mut cursor = 0;
    while cursor < group.len() {
        let p = group[cursor];
        for q in [p - size, p + size, p - 1, p + 1] {
            if mask[q] == tone {
                mask[q] = 0;
                group.push(q);
            }
        }
        cursor += 1;
    }
    tone
}

struct Roof {
    p: Vec2,
    axis: Vec2,
    length: f32,
    bus: bool,
    body_length: f32,
    body_width: f32,
    patch_width: f32,
}

/// Principal-axis envelope of a connected image component in pixels.
pub(super) fn envelope(group: &[usize], size: usize) -> (Vec2, Vec2, Vec2) {
    let point = |&i: &usize| Vec2::new((i % size) as f32, (i / size) as f32);
    let mean = group.iter().map(point).sum::<Vec2>() / group.len() as f32;
    let mut moments = Vec2::ZERO;
    for p in group.iter().map(point) {
        let d = p - mean;
        moments += Vec2::new(d.x * d.x - d.y * d.y, 2. * d.x * d.y);
    }
    let axis = Vec2::from_angle(0.5 * moments.y.atan2(moments.x));
    let mut lo = Vec2::splat(f32::INFINITY);
    let mut hi = -lo;
    for p in group.iter().map(point) {
        let along = Vec2::new(axis.dot(p - mean), axis.perp_dot(p - mean));
        lo = lo.min(along);
        hi = hi.max(along);
    }
    let shift = lo.midpoint(hi);
    let p = mean + axis * shift.x + axis.perp() * shift.y;
    (p, axis, hi - lo + 1.)
}

impl Roof {
    fn fit(group: &[usize], size: usize, tone: u8, meters: f32) -> Option<Self> {
        let (p, axis, span) = envelope(group, size);
        let [length, width] = (span * meters).to_array();
        let [accept, bus, body_length, body_width, patch_width, margin] = roof::evaluate([
            tone.into(),
            group.len() as f64,
            meters.into(),
            length.into(),
            width.into(),
        ])
        .map(|v| v as f32);
        let margin = margin.ceil();
        if accept == 0. || p.min_element() < margin || p.max_element() >= size as f32 - margin {
            return None;
        }
        Some(Self {
            p,
            axis,
            length,
            bus: bus > 0.,
            body_length,
            body_width,
            patch_width,
        })
    }

    fn classify(&self, survey: &Survey, net: &Classifier) -> Option<Vehicle> {
        let sample = |x: f32, y: f32| {
            survey.sample(self.p + (self.axis * y + self.axis.perp() * x) / survey.meters)
        };
        let [_, _, side_gap, end_gap, ..] = sampling::evaluate([0., 0.]).map(|v| v as f32);
        let mut paved = 0.;
        let mut dark = 0.;
        let mut yellow = [0.; 2];
        for (i, side) in [-1., 1.].into_iter().enumerate() {
            for j in -7..=7 {
                let t = j as f32 / 14.;
                let c = sample(
                    side * (self.body_width * 0.5 + side_gap),
                    self.body_length * t,
                );
                let d = sample(
                    t * self.body_width,
                    side * (self.body_length * 0.5 + end_gap),
                );
                let [_, road, shadow, ..] = evidence(c);
                dark += shadow;
                paved += road + evidence(d)[1];
                yellow[i] += hood(&sample, side, self.length, t * self.body_width);
            }
        }
        let patch = network::patch(
            |u, v| evidence(sample(u * self.patch_width, v * self.body_length))[4],
            None,
        );
        let confidence = net.score(&patch);
        let [accept, direction, shift] = detection::evaluate([
            self.bus.into(),
            self.length.into(),
            paved,
            dark,
            yellow[0],
            yellow[1],
            confidence.into(),
        ]);
        if accept == 0. {
            return None;
        }
        let forward = self.axis * direction as f32;
        let center = self.p + forward * shift as f32 / survey.meters;
        let [x, z] =
            ((center + 0.5 - survey.image.width() as f32 * 0.5) * survey.meters).to_array();
        Some(Vehicle {
            x,
            z,
            yaw: forward.x.atan2(-forward.y),
            length: self.body_length,
            bus: self.bus,
            curb: false,
            color: paint(&sample),
            confidence,
        })
    }
}

fn evidence(c: Vec3) -> [f64; 5] {
    pixel::evaluate(c.to_array().map(f64::from))
}

pub(super) fn pavement(c: Vec3) -> bool {
    evidence(c)[1] > 0.
}

fn hood(sample: &impl Fn(f32, f32) -> Vec3, side: f32, length: f32, x: f32) -> f64 {
    (0..4)
        .map(|i| {
            let d = sampling::evaluate([side.into(), i.into()])[4] as f32;
            evidence(sample(x, side * (length * 0.5 + d)))[3]
        })
        .sum()
}

impl Vehicle {
    pub(super) fn position(&self) -> Vec2 {
        Vec2::new(self.x, self.z)
    }

    pub(super) fn axis(&self) -> Vec2 {
        Vec2::new(self.yaw.sin(), -self.yaw.cos())
    }

    fn pair(&self, o: &Self) -> [f64; 2] {
        let delta = self.position() - o.position();
        pair::evaluate([
            self.bus.into(),
            o.bus.into(),
            delta.x.into(),
            delta.y.into(),
            self.yaw.into(),
            o.yaw.into(),
            self.length.into(),
            o.length.into(),
        ])
    }
}

pub(super) fn detect(region: &Region, dir: &Path) -> Result<Vec<Vehicle>> {
    let survey = Survey::read(region, dir)?;
    let buildings = serde_json::from_slice(&fs::read(dir.join(&region.footprints))?)?;
    let net = Classifier::train();
    let hits: Vec<_> = survey
        .candidates(buildings)
        .into_iter()
        .filter_map(|roof| roof.classify(&survey, &net))
        .collect();
    let roads = super::streets::curbs(region, dir)?;
    let mut grouped: Vec<_> = hits
        .iter()
        .filter(|v| {
            hits.iter().any(|o| v.pair(o)[0] > 0.)
                && !curbs::beside_road(v.position(), &roads, None)
        })
        .cloned()
        .collect();
    curbs::scan(&survey, &net, &roads, &mut grouped);
    grouped.sort_by(|a, b| {
        b.bus
            .cmp(&a.bus)
            .then_with(|| b.confidence.total_cmp(&a.confidence))
    });
    let mut selected = Vec::new();
    for v in grouped {
        if !selected.iter().any(|o| v.pair(o)[1] > 0.) {
            selected.push(v)
        }
    }
    Ok(selected)
}

fn paint(sample: &impl Fn(f32, f32) -> Vec3) -> [f32; 3] {
    let mut roof = Vec3::ZERO;
    for x in -1..=1 {
        for y in -1..=1 {
            let [.., u, v, _, _, _, _, _] = sampling::evaluate([x.into(), y.into()]);
            roof += sample(u as f32, v as f32);
        }
    }
    (roof / (9. * 255.)).to_array()
}

#[cfg(test)]
mod tests {
    use super::*;
    use image::Rgb;

    #[test]
    fn yellow_end_orients_a_bus_and_excludes_an_ordinary_white_trailer() {
        let net = Classifier::train();
        let detect = |hood| {
            let image = RgbImage::from_fn(160, 160, |i, j| match (i, j) {
                (61..=98, 75..=83) => Rgb([239, 241, 232]),
                (61..=98, 71..=74) => Rgb([49, 47, 56]),
                (99..=102, 76..=82) if hood => Rgb([251, 188, 42]),
                _ => Rgb([116, 115, 113]),
            });
            let survey = Survey { image, meters: 0.3 };
            survey
                .candidates(Vec::new())
                .iter()
                .find_map(|r| r.classify(&survey, &net))
        };
        let bus = detect(true).expect("isolated painted bus roof");
        assert!(bus.bus && !bus.curb && bus.axis().dot(Vec2::X) > 0.99);
        assert!((11.5..12.7).contains(&bus.length));
        assert!(detect(false).is_none());
    }

    #[test]
    fn curb_requires_a_bounded_car_shadow_away_from_intersections() {
        let net = Classifier::train();
        let road = (Vec2::new(-12., 0.), Vec2::new(12., 0.), 4.3);
        let crossing = (Vec2::new(0., -12.), Vec2::new(0., 12.), 4.3);
        let image = RgbImage::from_fn(210, 210, |x, y| match (x, y) {
            (98..112, 110..112) | (100..102 | 108..110, 113..118) => Rgb([43, 50, 61]),
            (98..112, 112..119) => Rgb([239, 236, 226]),
            _ => Rgb([137, 136, 130]),
        });
        let survey = Survey { image, meters: 0.3 };
        let mut cars = Vec::new();
        curbs::scan(&survey, &net, &[road], &mut cars);
        let c = cars.first().expect("parked car beside parallel lane");
        assert!(c.curb && c.axis().x > 0.99 && (c.z - 3.09).abs() < 0.02);
        cars.clear();
        curbs::scan(&survey, &net, &[road, crossing], &mut cars);
        assert!(cars.is_empty());
    }
}
