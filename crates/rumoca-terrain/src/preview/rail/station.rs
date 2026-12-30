//! Reuse surveyed station shells. Roof-only shelters must also lie beside
//! a rail platform, since road and bus shelters use the same OSM tag.
use super::{Board, Ground, Layers, Vec2, Vec3, local, quad};
use crate::{mesh::Mesh, rules};
use anyhow::Result;
use serde::Deserialize;
use serde_json::Value;
use std::{fs, path::Path};

#[derive(Deserialize)]
struct Shell {
    id: String,
    outline: Vec<[f32; 2]>,
    base: f32,
    height: f32,
}

pub(super) struct Building {
    center: Vec2,
    axis: Vec2,
    length: f32,
    width: f32,
    base: Option<f32>,
    height: f32,
    title: String,
}

pub(super) fn read(features: &[Value], footprints: &Path) -> Result<Vec<Building>> {
    let shells: Vec<Shell> = serde_json::from_slice(&fs::read(footprints)?)?;
    let mut platforms = vec![];
    for f in features.iter().filter(|f| {
        f["properties"]["railway"] == "platform" && f["geometry"]["type"] == "LineString"
    }) {
        let points: Vec<[f64; 2]> = serde_json::from_value(f["geometry"]["coordinates"].clone())?;
        platforms.extend(points.array_windows().map(|pair| pair.map(local)));
    }
    let mut buildings = vec![];
    for f in features {
        let tags = &f["properties"];
        if f["geometry"]["type"] != "MultiPolygon" {
            continue;
        }
        let station = tags["building"] == "train_station";
        let shelter = tags["building"] == "roof" && tags["shelter_type"] == "public_transport";
        if !station && !shelter {
            continue;
        }
        let name = tags["name"].as_str().unwrap_or_default();
        let id = f["id"].as_str().unwrap_or_default();
        if let Some(shell) = shells.iter().find(|s| s.id == id) {
            if station {
                let points = shell.outline.iter().copied().map(Vec2::from).collect();
                if let Some(b) = Building::new(points, Some(shell.base), shell.height, name) {
                    buildings.push(b);
                }
            }
            continue;
        }
        if shelter {
            let rings: Vec<Vec<Vec<[f64; 2]>>> =
                serde_json::from_value(f["geometry"]["coordinates"].clone())?;
            for points in rings
                .into_iter()
                .filter_map(|mut rings| (!rings.is_empty()).then(|| rings.remove(0)))
            {
                if let Some(b) =
                    Building::new(points.into_iter().map(local).collect(), None, 2.5, "")
                    && platforms.iter().any(|&[a, z]| {
                        let axis = (z - a).normalize_or_zero();
                        let d = b.center - a;
                        (d - axis * axis.dot(d).clamp(0., a.distance(z))).length() < b.width
                    })
                {
                    buildings.push(b);
                }
            }
        }
    }
    Ok(buildings)
}

impl Building {
    // Match the station roof to the same OSM shell used by both building LODs.
    pub(super) fn mapped([x, y, z, a, b, h, angle]: super::Solid, stops: &[Vec2]) -> Option<Self> {
        if a.min(b) < 1.5 || h < 1.25 {
            return None;
        }
        let center = Vec2::new(x, y);
        let u = Vec2::from_angle(angle);
        let v = u.perp();
        if !stops.iter().any(|p| {
            let d = *p - center;
            d.dot(u).abs() <= a && d.dot(v).abs() <= b
        }) {
            return None;
        }
        Some(Self {
            center,
            axis: if a >= b { u } else { v },
            length: 2. * a.max(b),
            width: 2. * a.min(b),
            base: Some(z - h),
            height: 2. * h,
            title: String::new(),
        })
    }

    fn new(mut points: Vec<Vec2>, base: Option<f32>, height: f32, title: &str) -> Option<Self> {
        if points.first() == points.last() {
            points.pop();
        }
        let axis = points
            .iter()
            .zip(points.iter().cycle().skip(1))
            .map(|(&a, &b)| b - a)
            .max_by(|a, b| a.length_squared().total_cmp(&b.length_squared()))?
            .try_normalize()?;
        let (mut lo, mut hi) = (Vec2::splat(f32::INFINITY), Vec2::splat(f32::NEG_INFINITY));
        for p in points {
            let uv = Vec2::new(p.dot(axis), p.dot(axis.perp()));
            lo = lo.min(uv);
            hi = hi.max(uv);
        }
        let span = hi - lo;
        let mid = hi.midpoint(lo);
        if span.min_element() < 1. || height < 2. {
            return None;
        }
        let center = axis * mid.x + axis.perp() * mid.y;
        Some(Self {
            center,
            axis,
            length: span.x,
            width: span.y,
            base,
            height,
            title: title.into(),
        })
    }

    fn layout(&self) -> [f32; 9] {
        rules::rail_station::evaluate(
            [
                self.length,
                self.width,
                self.height,
                f32::from(self.base.is_none()),
            ]
            .map(f64::from),
        )
        .map(|v| v as f32)
    }

    pub(super) fn boards(&self) -> Vec<Board> {
        let Some(base) = self.base else { return vec![] };
        if self.title.is_empty() {
            return vec![];
        }
        let [_, _, _, _, awning, _, panel, band, _] = self.layout();
        [-1., 1.]
            .map(|sign| {
                let right = self.axis * sign;
                let wall = self.center - right.perp() * (self.width / 2. + 0.1);
                Board::station(
                    &self.title,
                    wall.extend(base),
                    right,
                    awning + 0.22,
                    panel,
                    band,
                )
            })
            .into()
    }

    pub(super) fn draw(&self, ground: &Ground, scene: &mut Layers) {
        let [bays, overhang, rise, hip, awning, projection, _, _, post] = self.layout();
        let floor = self.base.unwrap_or_else(|| ground.at(self.center) + 0.38);
        let origin = self.center.extend(floor);
        let u = self.axis.extend(0.);
        let v = self.axis.perp().extend(0.);
        let (l, w, h) = (self.length / 2., self.width / 2., self.height);
        let (a, b) = (l + overhang, w + overhang);
        let eaves = origin + Vec3::Z * (h + 0.12);
        let ridge = eaves + Vec3::Z * rise;
        let steel = [0.125, 0.20, 0.19];
        let trim = [0.63, 0.57, 0.46];
        let mut block = |mesh: &mut Mesh, color, p: Vec3, x, y, z| {
            mesh.block(color, p, [u * x, v * y, Vec3::Z * z]);
            scene
                .solids
                .push([p.x, p.y, p.z, x, y, z, self.axis.to_angle()]);
        };
        block(&mut scene.paint, trim, eaves, a, b, 0.125);
        for sign in [-1., 1.] {
            let along = u * sign;
            let across = v * sign;
            let tip = ridge + along * (a - hip);
            quad(
                &mut scene.iron,
                steel,
                [
                    eaves + along * a + across * b,
                    eaves - along * a + across * b,
                    ridge - along * (a - hip),
                    tip,
                ],
            );
            scene.iron.tri(
                steel,
                [
                    eaves + along * a - across * b,
                    eaves + along * a + across * b,
                    tip,
                ]
                .map(|p| p.to_array()),
            );
            let edge = origin + across * (w - post * 0.4);
            if self.base.is_some() {
                let center = edge + Vec3::Z * awning + across * (projection / 2.);
                block(&mut scene.iron, steel, center, l, projection / 2., 0.105);
                block(&mut scene.slab, trim, edge + Vec3::Z * 0.35, l, post, 0.35);
            }
            for i in 0..=bays as usize {
                let t = i as f32 / bays - 0.5;
                let foot = edge + u * ((self.length - post) * t);
                let height = if self.base.is_some() { awning } else { h };
                block(
                    &mut scene.paint,
                    if self.base.is_some() { trim } else { steel },
                    foot + Vec3::Z * (height / 2.),
                    post / 2.,
                    post / 2.,
                    height / 2.,
                );
            }
        }
        if self.base.is_none() {
            block(&mut scene.slab, trim, origin - Vec3::Z * 0.41, l, w, 0.41);
            block(
                &mut scene.paint,
                steel,
                origin + Vec3::Z * 0.43,
                l * 0.47,
                0.24,
                0.095,
            );
        }
    }
}
