//! A compact set of paths and mapped areas drives both street geometry
//! and planting clearance. A vehicle loop is never a candidate plaza.
use super::{Layer, Material, Rgb, Span, dimensions, page::centerline};
use crate::{
    geodata::{Chart, Map},
    rules,
};
use anyhow::Result;
use glam::Vec2;
use std::collections::BTreeMap;

mod courts;
mod fountain;

#[derive(Default)]
struct Paths {
    lines: Vec<[Vec2; 2]>,
    rings: Vec<Ring>,
}

struct Ring {
    center: Vec2,
    radius: f32,
    cycleway: bool,
    spokes: Vec<Vec2>,
}

fn bounds(points: &[Vec2]) -> [Vec2; 2] {
    let mut lo = points[0];
    let mut hi = lo;
    for &p in points {
        lo = lo.min(p);
        hi = hi.max(p);
    }
    [lo, hi]
}

fn circle(points: &[Vec2]) -> Option<(Vec2, f32)> {
    let [lo, hi] = bounds(points);
    let center = lo.midpoint(hi);
    let (mut perimeter, mut area, mut near, mut far) = (0., 0., f32::INFINITY, 0_f32);
    for &[p, q] in points.array_windows() {
        perimeter += p.distance(q);
        area += (p - center).perp_dot(q - center);
        near = near.min(p.distance(center));
        far = far.max(p.distance(center));
    }
    let [radius] = rules::road_ring::evaluate(
        [(points.len() - 1) as f32, perimeter, area, near, far].map(f64::from),
    );
    (radius > 0.).then_some((center, radius as f32))
}

impl Paths {
    pub(crate) fn add(&mut self, points: &[Vec2], cycleway: bool) {
        self.lines.extend(points.array_windows().copied());
        if points.len() < 9 {
            return;
        }
        // Vector tiles often weld a lead-in or exit to the closed walk.
        let mut seen = BTreeMap::new();
        for (end, &p) in points.iter().enumerate() {
            let Some(start) = seen.insert(p.to_array().map(f32::to_bits), end) else {
                continue;
            };
            let Some((center, radius)) = circle(&points[start..=end]) else {
                continue;
            };
            let spokes = [start.checked_sub(1), Some(end + 1)]
                .into_iter()
                .flatten()
                .filter_map(|i| points.get(i).copied())
                .collect();
            self.rings.push(Ring {
                center,
                radius,
                spokes,
                cycleway,
            });
        }
    }

    pub(crate) fn plazas(&self, roads: &[Span]) -> Vec<Plaza> {
        let mut plazas = Vec::new();
        for inner in self.rings.iter().filter(|r| !r.cycleway) {
            let center = inner.center;
            let clearance = roads
                .iter()
                .filter(|s| s.draped())
                .map(|s| distance(center, [s.a.p, s.b.p]) - s.road.width)
                .fold(100., f32::min);
            for outer in &self.rings {
                if outer.radius <= inner.radius {
                    continue;
                }
                let linked = inner
                    .spokes
                    .iter()
                    .any(|p| (p.distance(outer.center) - outer.radius).abs() < 2.);
                let [deck, basin, lip, jet, lift] = rules::road_plaza::evaluate(
                    [
                        inner.radius,
                        outer.radius,
                        center.distance(outer.center),
                        linked.into(),
                        clearance,
                        0.,
                        dimensions().pavement_height,
                    ]
                    .map(f64::from),
                )
                .map(|v| v as f32);
                if deck > 0. {
                    plazas.push(Plaza {
                        center,
                        deck,
                        basin,
                        lip,
                        jet,
                        lift,
                    });
                    break;
                }
            }
        }
        plazas
    }
}

fn distance(p: Vec2, [a, b]: [Vec2; 2]) -> f32 {
    let u = b - a;
    let t = ((p - a).dot(u) / u.length_squared().max(1e-6)).clamp(0., 1.);
    p.distance(a + u * t)
}

struct Basin {
    center: Vec2,
    radius: f32,
}

struct Plaza {
    pub(crate) center: Vec2,
    pub(crate) deck: f32,
    basin: f32,
    lip: f32,
    jet: f32,
    lift: f32,
}

#[derive(Default)]
pub(crate) struct Survey {
    paths: Paths,
    plazas: Vec<Plaza>,
    rinks: Vec<courts::Court>,
    paved: Vec<Vec<Vec2>>,
    pitches: Vec<(Vec<Vec2>, String)>,
}

impl Survey {
    pub(crate) fn read(map: &Map, chart: Chart, roads: &[Span]) -> Result<Self> {
        let mut survey = Self::default();
        let mut paths = Paths::default();
        let mut basins = Vec::new();
        let mut rinks = Vec::new();
        for way in &map.elements {
            let tag = |name: &str| way.tags.get(name).map_or("", String::as_str);
            if tag("tunnel") == "yes" || tag("bridge") == "yes" || tag("junction") == "roundabout" {
                continue;
            }
            if tag("amenity") == "fountain" {
                let points = centerline(way, chart)?;
                if points.is_empty() {
                    continue;
                }
                let [lo, hi] = bounds(&points);
                basins.push(Basin {
                    center: lo.midpoint(hi),
                    radius: ((hi - lo).min_element() / 2.).max(1.25),
                });
            } else if matches!(tag("leisure"), "pitch" | "ice_rink") {
                let points = centerline(way, chart)?;
                if tag("leisure") == "ice_rink" && points.len() == 1 {
                    rinks.push(points[0]);
                } else {
                    let sport = if tag("leisure") == "ice_rink" {
                        "ice_skating"
                    } else {
                        tag("sport")
                    };
                    survey.pitches.push((points, sport.to_owned()));
                }
            } else if matches!(tag("highway"), "pedestrian" | "footway" | "cycleway")
                || tag("place") == "square"
                || tag("amenity") == "marketplace"
            {
                let points = centerline(way, chart)?;
                if tag("area") == "yes" {
                    survey.paved.push(points);
                } else if !matches!(tag("surface"), "dirt" | "earth" | "unpaved" | "gravel") {
                    paths.add(&points, tag("highway") == "cycleway");
                }
            }
        }
        for p in rinks {
            survey.rinks.push(courts::rink(p, &paths.lines));
        }
        for mut plaza in paths.plazas(roads) {
            if let Some(i) = basins
                .iter()
                .position(|b| b.center.distance(plaza.center) < plaza.basin)
            {
                let mapped = basins.remove(i);
                plaza.basin = mapped.radius.min(plaza.deck * 0.7);
                plaza.center = mapped.center;
            }
            survey.plazas.push(plaza);
        }
        for Basin { center, radius } in basins {
            let [deck, basin, lip, jet, lift] = rules::road_plaza::evaluate(
                [0., 0., 0., 0., 0., radius, dimensions().pavement_height].map(f64::from),
            )
            .map(|v| v as f32);
            survey.plazas.push(Plaza {
                center,
                deck,
                basin,
                lip,
                jet,
                lift,
            });
        }
        survey.paths = paths;
        Ok(survey)
    }

    pub(super) fn draw(&self, layer: &mut Layer<'_>, detailed: bool) {
        for points in &self.paved {
            polygon(
                layer,
                points,
                [0.48, 0.378, 0.286],
                dimensions().pavement_height * 0.80,
                detailed,
            );
        }
        for (points, sport) in &self.pitches {
            courts::pitch(points, sport, detailed, layer);
        }
        for court in &self.rinks {
            court.draw(layer, detailed);
        }
        for plaza in &self.plazas {
            plaza.draw(layer, &self.paths.lines, detailed);
        }
    }

    #[cfg(terrain_survey)]
    pub(crate) fn clearings(&self, mut emit: impl FnMut(&[Vec2])) {
        for points in &self.paved {
            emit(points);
        }
        for court in &self.rinks {
            emit(&court.outline());
        }
        for plaza in &self.plazas {
            let mut outline: Vec<_> = (0..24)
                .map(|i| {
                    plaza.center
                        + Vec2::from_angle(i as f32 * std::f32::consts::TAU / 24.)
                            * plaza.deck.max(plaza.basin)
                })
                .collect();
            outline.push(outline[0]);
            emit(&outline);
        }
    }
}

fn polygon(layer: &mut Layer<'_>, points: &[Vec2], rgb: Rgb, lift: f32, detailed: bool) {
    if points.len() < 4 || points.len() > 2048 || points.first() != points.last() {
        return;
    }
    let vertices = points
        .iter()
        .flat_map(|p| [p.x as f64, p.y as f64])
        .collect::<Vec<_>>();
    let Ok(triangles) = earcutr::earcut(&vertices, &[], 2) else {
        return;
    };
    for ix in triangles.as_chunks::<3>().0 {
        let [a, b, c] = ix.map(|i| points[i].extend(lift).to_array());
        layer.band(
            if detailed {
                Material::Concrete
            } else {
                Material::Plain
            },
            rgb,
            [a, b],
            [c, c],
        );
    }
}

fn wall(layer: &mut Layer<'_>, [a, b]: [Vec2; 2], width: f32, base: f32, top: f32, color: Rgb) {
    let Some(grid) = layer.ground else {
        return;
    };
    let center = a.midpoint(b);
    if !grid.owns([center.extend(0.); 3]) {
        return;
    }
    let direction = (b - a).normalize_or_zero();
    let side = direction.perp() * width / 2.;
    let points = [a - side, b - side, b + side, a + side];
    let level = |p: Vec2| grid.at(p.x, -p.y);
    let low = points.map(|p| p.extend(level(p) + base).to_array());
    let high = points.map(|p| p.extend(level(p) + top).to_array());
    for i in 0..4 {
        let j = (i + 1) % 4;
        layer
            .mesh
            .plain
            .strip(color, [low[i], low[j]], [high[i], high[j]]);
    }
    layer
        .mesh
        .plain
        .strip(color, [high[0], high[1]], [high[3], high[2]]);
    layer.mesh.stair_boxes.push([
        center.x,
        center.y,
        level(center) + (base + top) / 2.,
        a.distance(b) / 2.,
        width / 2.,
        (top - base) / 2.,
        direction.to_angle(),
    ]);
}
