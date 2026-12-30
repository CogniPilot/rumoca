//! Deterministic ambient routes on generated pavement. Occupancy comes from
//! a neural prior; movement never enters the physics or navigation graph.
mod blocks;
mod driving;
mod network;
#[cfg(test)]
mod replay;

use super::{Cell, Crossings, Grid, Kind, Span, cell, dimensions};
use crate::rules;
use anyhow::Result;
use glam::{Vec2, Vec3};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};

struct Section {
    lane: f32,
    inner: f32,
    outer: f32,
    turn: f32,
    step: f32,
    grade: f32,
    radius: f32,
    limit: usize,
}

impl Section {
    fn at(width: f32) -> Self {
        let dims = dimensions();
        let [lane, inner, outer, turn, step, grade, radius, limit] =
            rules::activity_section::evaluate(
                [width, dims.curb_width, dims.walk_width].map(f64::from),
            )
            .map(|x| x as f32);
        Self {
            lane,
            inner,
            outer,
            turn,
            step,
            grade,
            radius,
            limit: limit as usize,
        }
    }
}

#[derive(Deserialize)]
struct Parcel {
    outline: Vec<[f32; 2]>,
}

#[derive(Default)]
struct Frontage {
    walls: BTreeMap<Cell, Vec<[Vec2; 2]>>,
    centers: Vec<Vec2>,
}
impl Frontage {
    fn read(path: &Path) -> Result<Self> {
        let parcels: Vec<Parcel> = serde_json::from_slice(&fs::read(path)?)?;
        let mut result = Self::default();
        for parcel in parcels {
            let points: Vec<_> = parcel.outline.into_iter().map(Vec2::from).collect();
            if points.is_empty() {
                continue;
            }
            result
                .centers
                .push(points.iter().sum::<Vec2>() / points.len() as f32);
            for (&a, &b) in points.iter().zip(points.iter().cycle().skip(1)) {
                result.wall(a, b);
            }
        }
        Ok(result)
    }

    fn wall(&mut self, a: Vec2, b: Vec2) {
        let (x, y) = cell(a.min(b) - 2.);
        let (i, j) = cell(a.max(b) + 2.);
        for u in x..=i {
            for v in y..=j {
                self.walls.entry((u, v)).or_default().push([a, b]);
            }
        }
    }

    fn blocked(&self, p: Vec2, radius: f32) -> bool {
        self.walls
            .get(&cell(p))
            .is_some_and(|walls| walls.iter().any(|&[a, b]| distance(a, b, p) < radius))
    }
}

fn distance(a: Vec2, b: Vec2, p: Vec2) -> f32 {
    let d = b - a;
    p.distance(a + d * ((p - a).dot(d) / d.length_squared().max(1e-6)).clamp(0., 1.))
}

fn usable(s: &Span) -> bool {
    matches!(s.road.kind, Kind::Main | Kind::Residential) && s.draped() && s.road.level == 0
}

struct Pathway {
    walk: bool,
    main: f64,
    points: Vec<Vec2>,
}

#[derive(Serialize)]
struct Activity {
    routes: Vec<Route>,
}

#[derive(Serialize)]
struct Route {
    id: u32,
    walk: bool,
    speed: f32,
    offset: f32,
    activity: [f32; 2],
    threshold: f32,
    points: Vec<[f32; 4]>,
    #[serde(rename = "wheelTravel", skip_serializing_if = "Vec::is_empty")]
    wheel_travel: Vec<f32>,
}

fn sidewalk(spans: &[Span], side: f32) -> Option<Pathway> {
    let first = spans.first()?;
    let section = Section::at(first.road.width);
    // Both directions use the same sidewalk, clear of its lamp and hydrant strip.
    let stations: Vec<_> = spans.iter().map(|s| s.a).chain([spans.last()?.b]).collect();
    let point = |s: &super::Station, offset| s.p + s.normal * (side * offset);
    let outward = stations.iter().map(|s| point(s, section.inner));
    let inward = stations.iter().rev().map(|s| point(s, section.outer));
    let mut points: Vec<_> = outward.chain(inward).collect();
    points.push(points[0]);
    Some(Pathway {
        walk: true,
        main: f64::from(first.road.kind == Kind::Main),
        points,
    })
}

fn footpaths(spans: &[Span], crossings: &Crossings) -> Vec<Pathway> {
    let mut paths = Vec::new();
    for side in [-1., 1.] {
        let walkable = |s: &Span| {
            if !usable(s) || crossings.approach(s).is_some() {
                return false;
            }
            let mid = s.a.p.midpoint(s.b.p);
            let normal = s.a.normal.midpoint(s.b.normal);
            let h = (s.a.height() + s.b.height()) * 0.5;
            !crossings.blocked(s, mid + normal * (s.road.width + 0.75) * side, h)
        };
        for road in
            spans.chunk_by(|a, b| a.road.id == b.road.id && a.b.p.distance_squared(b.a.p) < 0.001)
        {
            paths.extend(
                road.split(|s| !walkable(s))
                    .filter(|run| run.len() > 2)
                    .filter_map(|run| sidewalk(run, side)),
            );
        }
    }
    paths
}

struct Survey<'a> {
    section: Section,
    grid: &'a dyn super::Elevation,
    center: Vec2,
    half: f32,
    crossings: &'a Crossings<'a>,
    frontage: Frontage,
}

impl Survey<'_> {
    fn point(&self, p: Vec2, walk: bool) -> Option<Vec3> {
        let margin = if walk { 0.52 } else { 1.15 };
        if (p - self.center).abs().max_element() > self.half - margin
            || self.frontage.blocked(p, margin)
        {
            return None;
        }
        if !walk
            && !self.crossings.near(p, |s| {
                usable(s) && distance(s.a.p, s.b.p, p) + margin < s.road.width
            })
        {
            return None;
        }
        let lift = dimensions().pavement_height + if walk { dimensions().curb_height } else { 0. };
        Some(p.extend(self.grid.at(p.x, -p.y) + lift))
    }

    fn route(&self, path: Pathway) -> Option<Route> {
        let walk = path.walk;
        let mut prev = self.point(*path.points.first()?, walk)?;
        let mut points = vec![prev.extend(0.).to_array()];
        let mut length = 0.;
        let mut grade = 0_f32;
        let samples = path.points.array_windows().flat_map(|&[a, b]| {
            let count = (a.distance(b) / self.section.step).ceil() as usize;
            (1..=count).map(move |i| a.lerp(b, i as f32 / count as f32))
        });
        for sample in samples {
            let p = self.point(sample, walk)?;
            let delta = p - prev;
            let distance = delta.length();
            if distance < 0.01 {
                continue;
            }
            grade = grade.max((delta.z / distance).abs());
            if grade > self.section.grade {
                return None;
            }
            length += distance;
            points.push(p.extend(length).to_array());
            prev = p;
        }
        if points.len() < 4 {
            return None;
        }
        let [x, y, _, _] = points[points.len() / 2];
        let nearby = self
            .frontage
            .centers
            .iter()
            .filter(|&&p| p.distance_squared(Vec2::new(x, y)) < self.section.radius.powi(2))
            .count();
        let [built, slope] = rules::activity_context::evaluate([
            nearby as f64,
            grade.into(),
            self.section.grade.into(),
        ]);
        let mut hash = Sha256::new();
        hash.update([u8::from(walk)]);
        for &[x, y, _, _] in &points {
            hash.update(x.to_le_bytes());
            hash.update(y.to_le_bytes());
        }
        let seed = hash.finalize();
        let word = |i| u32::from_le_bytes(seed[i..i + 4].try_into().unwrap());
        let draw = |i| f64::from(word(i)) / (f64::from(u32::MAX) + 1.);
        let actor = f64::from(walk);
        let [eligible, speed, offset] = rules::activity::evaluate([
            actor,
            path.main,
            built,
            slope,
            length.into(),
            draw(4),
            draw(8),
        ]);
        if eligible <= 0. {
            return None;
        }
        let activity = network::Model::trained().occupancy([actor, path.main, built, slope]);
        Some(Route {
            id: word(0),
            walk,
            speed: speed as f32,
            offset: offset as f32,
            activity,
            threshold: draw(12) as f32,
            wheel_travel: Vec::new(),
            points,
        })
    }
}

pub(super) fn export(
    spans: &[Span],
    crossings: &Crossings,
    grid: &Grid,
    footprints: &Path,
    path: &Path,
) -> Result<()> {
    let survey = Survey {
        section: Section::at(4.3),
        grid,
        center: Vec2::ZERO,
        half: grid.size * 0.5,
        crossings,
        frontage: Frontage::read(footprints)?,
    };
    routes(spans, survey, path)
}

pub(super) fn page(
    spans: &[Span],
    grid: &crate::geodata::Raster,
    footprints: &Path,
    path: &Path,
) -> Result<()> {
    let half = (grid.step * (grid.side - 1) as f64 * 0.5) as f32;
    let center = Vec2::new(grid.west as f32 + half, -grid.south as f32 - half);
    let survey = Survey {
        section: Section::at(4.3),
        grid,
        center,
        half,
        crossings: &Crossings::new(spans),
        frontage: Frontage::read(footprints)?,
    };
    routes(spans, survey, path)
}

fn routes(spans: &[Span], survey: Survey<'_>, path: &Path) -> Result<()> {
    let crossings = survey.crossings;
    let mut routes = Vec::new();
    let mut ids = BTreeSet::new();
    for candidate in [
        blocks::cars(spans, crossings, &survey.section),
        footpaths(spans, crossings),
    ] {
        let mut batch: Vec<_> = candidate
            .into_iter()
            .filter_map(|p| survey.route(p))
            .filter(|r| ids.insert(r.id))
            .collect();
        batch.sort_by_key(|route| route.id);
        batch.truncate(survey.section.limit);
        for route in batch {
            if route.walk {
                routes.push(route);
            } else {
                driving::append(&survey, route, &mut ids, &mut routes);
            }
        }
    }
    fs::write(path, serde_json::to_vec(&Activity { routes })?)?;
    Ok(())
}
