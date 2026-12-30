//! Street appearance from survey centerlines and deck profiles. Widths, lane
//! markings and walks are estimates, not a source of collision or route data.
pub(crate) mod activity;
mod clearance;
pub(crate) mod grade;
mod hardware;
pub(crate) mod page;
mod tiles;
use super::{Region, surface::Grid};
pub(super) use crate::streets::{
    ASPHALT, EDGE, SLAB, YELLOW, dimensions, drape::partition, pavement::Pavement,
};
use crate::streets::{
    Cell, Crossings, Deck, Elevation, Kind, Layer, Mesh, Rgb, Roadway, Span, Station, cell, decks,
    markings, subdivide, supports,
};
#[cfg(test)]
use crate::streets::{join, profile};
use anyhow::{Result, ensure};
use glam::Vec2;
use serde::Deserialize;
use std::{fs, path::Path};
impl Elevation for Grid {
    fn at(&self, x: f32, z: f32) -> f32 {
        self.at(x, z)
    }
}

impl Elevation for super::region::Heights {
    fn at(&self, x: f32, z: f32) -> f32 {
        self.at(x, z)
    }
}

#[derive(Deserialize)]
struct Network {
    roads: Vec<Road>,
    decks: Vec<Deck>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Road {
    #[serde(default)]
    oneway: bool,
    #[serde(default)]
    lanes: usize,
    #[serde(default)]
    bridge: bool,
    #[serde(default)]
    level: i32,
    class: String,
    paths: Vec<Vec<[f64; 2]>>,
    half_width: f32,
    deck: Option<String>,
}

fn project(region: &Region) -> impl Fn(f64, f64) -> Vec2 {
    let [w, s, e, n] = region.site.bounds;
    move |x: f64, y: f64| {
        Vec2::new(
            ((x - (w + e) * 0.5) * region.scale) as f32,
            ((y - (s + n) * 0.5) * region.scale) as f32,
        )
    }
}

/// Street centerlines with walks in viewer X,Z (south positive), half widths in metres.
pub(super) fn curbs(region: &Region, objects: &Path) -> Result<Vec<(Vec2, Vec2, f32)>> {
    centerlines(region, objects, true)
}

pub(super) fn centerlines(
    region: &Region,
    objects: &Path,
    with_walk: bool,
) -> Result<Vec<(Vec2, Vec2, f32)>> {
    let network: Network = serde_json::from_slice(&fs::read(objects.join(&region.roads))?)?;
    let local = project(region);
    let mut segments = Vec::new();
    for road in network.roads {
        let walk = road.deck.is_none()
            && matches!(
                Kind::from_class(&road.class),
                Some(Kind::Main | Kind::Residential)
            );
        if walk != with_walk {
            continue;
        }
        for path in road.paths {
            let p = |[x, y]: [f64; 2]| local(x, y) * Vec2::new(1., -1.);
            segments.extend(
                path.array_windows()
                    .map(|&[a, b]| (p(a), p(b), road.half_width)),
            );
        }
    }
    segments.retain(|(a, b, _)| a.distance_squared(*b) > 0.0001);
    Ok(segments)
}

fn survey(network: Network, region: &Region, grid: &dyn Elevation, limit: f32) -> Vec<Span> {
    let local = project(region);
    let mut spans = Vec::new();
    for road in network.roads {
        let Some(kind) = Kind::from_class(&road.class) else {
            continue;
        };
        if road.deck.is_some() {
            continue;
        }
        for path in road.paths {
            let mut points: Vec<_> = path.into_iter().map(|[x, y]| (local(x, y), 0.)).collect();
            points.dedup_by(|a, b| a.0.distance_squared(b.0) < 0.0001);
            let way = Roadway {
                oneway: road.oneway,
                lanes: road.lanes,
                bridge: road.bridge,
                id: spans.len(),
                kind,
                width: road.half_width,
                level: road.level,
            };
            subdivide(way, &points, None, grid, limit, &mut spans);
        }
    }
    for mut deck in network.decks {
        let mut points: Vec<_> = deck
            .centerline
            .iter()
            .map(|&[x, y, s]| (local(x, y), s))
            .collect();
        for (s, h) in &mut deck.profile {
            if h.is_some() {
                continue;
            }
            let Some(&[(a, u), (b, v)]) = points
                .array_windows()
                .find(|pair| pair[0].1 <= *s && *s <= pair[1].1)
            else {
                continue;
            };
            let p = a.lerp(b, ((*s - u) / (v - u)) as f32);
            *h = Some(grid.at(p.x, -p.y));
        }
        // Some measured centerlines run against traffic. Reverse the traversal
        // while retaining each point's original elevation station.
        let traffic = match deck.direction.as_deref() {
            Some("southbound") => -Vec2::Y,
            Some("northbound") => Vec2::Y,
            Some("eastbound") => Vec2::X,
            Some("westbound") => -Vec2::X,
            _ => Vec2::ZERO,
        };
        if let (Some((a, _)), Some((b, _))) = (points.first(), points.last())
            && (*b - *a).dot(traffic) < 0.
        {
            points.reverse();
        }
        let kind = if deck.lanes >= 3 {
            Kind::Motorway
        } else {
            Kind::Main
        };
        let way = Roadway {
            oneway: false,
            lanes: 0,
            bridge: false,
            id: spans.len(),
            kind,
            width: deck.half_width,
            level: 1,
        };
        subdivide(way, &points, Some(&deck), grid, limit, &mut spans);
    }
    spans
}

pub(super) fn extend(
    grid: &super::region::Heights,
    region: &Region,
    network: serde_json::Value,
    out: &Path,
    trees: &mut Vec<[f32; 5]>,
) -> Result<()> {
    let mut spans = survey(
        serde_json::from_value(network)?,
        region,
        grid,
        f32::INFINITY,
    );
    let [w, _, e, _] = region.site.bounds;
    let half = ((e - w) * region.scale * 0.5) as f32;
    spans.retain(|s| s.a.p.midpoint(s.b.p).abs().max_element() >= half);
    ensure!(
        !spans.is_empty(),
        "Road data excludes the additional survey area"
    );
    let crossings = Crossings::new(&spans);
    let mut mesh = Mesh::default();
    for (span, station) in spans.iter().zip(markings::stations(&spans)) {
        let mut layer = Layer {
            mesh: &mut mesh,
            step: grid.step(),
            ground: Some(grid),
        };
        span.draw(grid, &crossings, &mut layer, station);
    }
    clearance::retain_off_street(&mesh, trees);
    mesh.append_tiles(&out.join("streets.glb"))
}

pub(super) fn export(
    grid: &mut Grid,
    region: &Region,
    objects: &Path,
    output: &Path,
    records: &mut Vec<[f32; 5]>,
) -> Result<()> {
    let network: Network = serde_json::from_slice(&fs::read(objects.join(&region.roads))?)?;
    let mut spans = survey(network, region, grid, grid.size / 2.);
    grade::fit(&mut spans, grid);
    decks::weld(&mut spans);
    decks::export(&spans, &output.with_file_name("bridge-decks.json"))?;
    ensure!(
        !spans.is_empty(),
        "No supported roads in {}",
        region.site.name
    );
    let crossings = Crossings::new(&spans);
    let mut mesh = Mesh::default();
    let [west, _, east, _] = region.site.bounds;
    let step = ((east - west) * region.scale) as f32
        / (crate::ground::CELLS << crate::ground::MAX_LEVEL) as f32;
    for (span, station) in spans.iter().zip(markings::stations(&spans)) {
        let mut layer = Layer {
            mesh: &mut mesh,
            step,
            ground: span.draped().then_some(grid),
        };
        span.draw(grid, &crossings, &mut layer, station);
    }
    let before = records.len();
    clearance::retain_off_street(&mesh, records);
    eprintln!(
        "{}: excluded {} of {before} preview stems touching pavement",
        region.site.name,
        before - records.len()
    );
    let lights = hardware::draw(
        &mut mesh, &spans, &crossings, grid, region, objects, records,
    )?;
    supports::draw(&mut mesh, &spans, &crossings, grid);
    fs::write(output.with_file_name("street-lights.bin"), lights)?;
    activity::export(
        &spans,
        &crossings,
        grid,
        &objects.join(&region.footprints),
        &output.with_file_name("activity.json"),
    )?;
    mesh.write_tiles(output)?;
    fs::write(output, mesh.glb()?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn segment(id: usize, direction: Vec2, height: Option<f32>) -> Span {
        let at = |p| Station {
            p,
            normal: direction.perp(),
            ground: 217.,
            fill: false,
            grade: height,
        };
        Span {
            a: at(-direction),
            b: at(direction),
            road: Roadway {
                oneway: false,
                lanes: 0,
                bridge: false,
                id,
                kind: Kind::Residential,
                level: 0,
                width: 4.3,
            },
            distance: 0.,
        }
    }

    #[test]
    fn crossing_cuts_back_walks_only_on_the_same_level() {
        let bar = segment(0, Vec2::X, None);
        let stem = segment(1, Vec2::Y, None);
        let elevated = segment(2, Vec2::Y, Some(223.));
        let spans = [bar, stem];
        let crossings = Crossings::new(&spans);
        assert!(crossings.blocked(&bar, Vec2::Y * 5., 217.));
        assert!(!crossings.blocked(&bar, Vec2::X * 8., 217.));
        assert!(!elevated.obstructs(&bar, Vec2::ZERO, 223.));
        assert!(!bar.obstructs(&elevated, Vec2::ZERO, 217.));
        assert!(!bar.obstructs(&bar, Vec2::ZERO, 217.));
    }

    #[test]
    fn urban_stop_bar_follows_the_incoming_lane_and_skips_overpasses() {
        let mut approach = segment(0, Vec2::X, None);
        approach.a.p = Vec2::X * 6.5;
        approach.b.p = Vec2::X * 9.5;
        let mut street = segment(1, Vec2::Y, None);
        street.road.kind = Kind::Main;
        let network = [approach, street];
        let crossings = Crossings::new(&network);
        assert_eq!(crossings.approach(&approach), Some(1.));
        std::mem::swap(&mut approach.a, &mut approach.b);
        assert_eq!(crossings.approach(&approach), Some(-1.));
        approach.b.grade = Some(224.);
        assert_eq!(crossings.approach(&approach), None);
    }

    #[test]
    fn approach_blends_into_ground_and_reaches_the_surveyed_deck() {
        let deck = [(0., None), (0.5, Some(225.5)), (1., None)];
        assert_eq!(profile(&deck, 0., 218.), Some(218.));
        assert_eq!(profile(&deck, 0.25, 218.), Some(221.75));
        assert_eq!(profile(&deck, 0.5, 217.), Some(225.5));
        assert_eq!(profile(&deck, 1., 221.), Some(221.));
        assert_eq!(profile(&[], 0.5, 221.), None);
    }

    #[test]
    fn miter_preserves_width_on_both_arms_and_excludes_trails() {
        let m = join(Vec2::X, Vec2::Y);
        assert!((m - Vec2::new(-1., 1.)).length() < 1e-6);
        assert!(Kind::from_class("S1710").is_none());
        assert!(Kind::from_class("R1011").is_none());
    }
}
