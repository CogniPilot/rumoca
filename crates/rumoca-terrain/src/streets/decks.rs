//! Join source ways into one bridge ribbon. Use the same deck normals and
//! longitudinal planes to drive the survey's wheel and airborne contact sampler.
use super::{Crossings, Kind, Span, Station, dimensions};
use crate::rules::{road_plane, road_rail};
#[cfg(terrain_survey)]
use anyhow::Result;
use glam::Vec2;
use std::collections::BTreeMap;
#[cfg(terrain_survey)]
use std::{fs, path::Path};

#[derive(Clone, Copy)]
struct End {
    index: usize,
    start: bool,
    dir: Vec2,
}
impl End {
    fn station(self, spans: &mut [Span]) -> &mut Station {
        let s = &mut spans[self.index];
        if self.start { &mut s.a } else { &mut s.b }
    }
    fn set(self, spans: &mut [Span], p: Vec2, normal: Vec2, width: f32) {
        let w = spans[self.index].road.width;
        let station = self.station(spans);
        station.p = p;
        station.normal = normal * if self.start { width / w } else { -width / w };
    }
}

fn weld_node(spans: &mut [Span], ends: &[End]) {
    // At a fork keep the main through lanes aligned. Do not join crossing streets.
    let Some((a, b)) = ends
        .iter()
        .enumerate()
        .flat_map(|(i, &a)| ends[i + 1..].iter().map(move |&b| (a, b)))
        .min_by(|(a, b), (c, d)| a.dir.dot(b.dir).total_cmp(&c.dir.dot(d.dir)))
    else {
        return;
    };
    let (x, y) = (*a.station(spans), *b.station(spans));
    // At street level join matching pavements across source-way splits,
    // but never taper a narrow side road onto a wider carriageway.
    if (x.grade.is_none()
        && y.grade.is_none()
        && (spans[a.index].road.width - spans[b.index].road.width).abs() > 0.01)
        || a.dir.dot(b.dir) > -0.6
        || (x.height() - y.height()).abs() > 0.25
    {
        return;
    }
    let width = (spans[a.index].road.width + spans[b.index].road.width) * 0.5;
    let p = x.p.midpoint(y.p);
    let normal = super::join(-b.dir, a.dir);
    a.set(spans, p, normal, width);
    b.set(spans, p, -normal, width);
}

pub(crate) fn weld(spans: &mut [Span]) {
    let mut nodes = BTreeMap::new();
    let mut start = 0;
    for path in spans.chunk_by(|a, b| a.road.id == b.road.id) {
        let end = start + path.len() - 1;
        for (i, head) in [(start, true), (end, false)] {
            let s = spans[i];
            let (p, q) = if head { (s.a.p, s.b.p) } else { (s.b.p, s.a.p) };
            let key = p.to_array().map(|x| (10. * x).round() as i32);
            nodes.entry(key).or_insert_with(Vec::new).push(End {
                index: i,
                start: head,
                dir: (q - p).normalize(),
            });
        }
        start = end + 1;
    }
    for node in nodes.values() {
        weld_node(spans, node);
    }
}

fn conflict(other: &Span, p: Vec2, height: f32) -> bool {
    let d = other.b.p - other.a.p;
    let t = (p - other.a.p).dot(d) / d.length_squared();
    if !(0. ..=1.).contains(&t) {
        return false;
    }
    let gap = p.distance(other.a.p + t * d);
    let delta = height - other.a.height() - (other.b.height() - other.a.height()) * t;
    road_rail::evaluate([gap, other.road.width, delta, dimensions().parapet_width].map(f64::from))
        [0]
        > 0.
}

pub(crate) fn clear(span: &Span, crossings: &Crossings, side: f32, width: f32) -> bool {
    let edge = |s: Station| s.p + s.normal * width * side;
    let (a, b) = (edge(span.a), edge(span.b));
    [0.10, 0.5, 0.90].into_iter().all(|t| {
        let p = a.lerp(b, t);
        let height = span.a.height() * (1. - t) + span.b.height() * t;
        !crossings.near(p, |s| s.road.id != span.road.id && conflict(s, p, height))
    })
}

fn plane(span: &Span) -> ([f64; 9], bool) {
    let dims = dimensions();
    let walk = matches!(span.road.kind, Kind::Main | Kind::Residential);
    let width = span.road.width + if walk { dims.walk_width } else { 0. };
    let d = span.b.p - span.a.p;
    let axis = d.normalize();
    let [x, z, extent, slope, thickness, raised] = road_plane::evaluate(
        [
            d.length(),
            span.a.height(),
            span.b.height(),
            span.a.ground,
            span.b.ground,
            axis.dot(span.a.normal),
            axis.dot(span.b.normal),
            width,
            dims.pavement_height,
            dims.slab_depth,
        ]
        .map(f64::from),
    );
    let dir = axis.as_dvec2().normalize();
    let center = span.a.p.as_dvec2() + dir * x;
    (
        [
            center.x,
            center.y,
            z,
            dir.x,
            dir.y,
            extent,
            width.into(),
            slope,
            thickness,
        ],
        raised > 0.,
    )
}

pub(crate) fn raised(span: &Span) -> bool {
    plane(span).1
}
#[cfg(terrain_survey)]
pub(crate) fn export(spans: &[Span], path: &Path) -> Result<()> {
    let rows = spans
        .iter()
        .filter(|s| !s.draped())
        .map(|s| plane(s).0)
        .collect::<Vec<_>>();
    fs::write(path, serde_json::to_vec(&rows)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::super::Roadway;
    use super::*;

    fn span(id: usize, a: Vec2, b: Vec2, level: f32) -> Span {
        let normal = (b - a).normalize().perp();
        let station = |p| Station {
            p,
            normal,
            ground: 150.,
            fill: false,
            grade: Some(level),
        };
        Span {
            a: station(a),
            b: station(b),
            distance: 0.,
            road: Roadway {
                id,
                kind: Kind::Motorway,
                width: 4.,
                bridge: true,
                level: 1,
                oneway: false,
                lanes: 2,
            },
        }
    }

    #[test]
    fn pavement_edges_share_a_miter_across_opposite_way_directions() {
        let a = span(1, -Vec2::X * 10., Vec2::ZERO, 157.);
        let mut b = span(2, Vec2::new(10., 3.), Vec2::ZERO, 157.);
        b.road.width = 4.5;
        let mut spans = [a, b];
        weld(&mut spans);
        let [a, b] = spans;
        let tip = a.b.normal * a.road.width;
        assert!((tip + b.b.normal * b.road.width).length() < 1e-5);
        assert!((tip.y - 4.25).abs() < 1e-5);
        let [x, _, _, _, _, half, ..] = plane(&a).0;
        assert!(x + half > f64::from(tip.x.abs()) - 0.05);
    }

    #[test]
    fn approach_reaches_the_ground_and_rail_clears_only_the_merging_lane() {
        let mut a = span(1, -Vec2::X * 6., Vec2::X * 6., 151.);
        a.a.grade = None;
        let [x, _, h, _, _, _, _, slope, depth] = plane(&a).0;
        assert!((h + (-6. - x) * slope - 150.).abs() < 1e-6);
        let top = h + (6. - x) * slope;
        assert!((top - 151. - f64::from(dimensions().pavement_height)).abs() < 1e-6);
        assert_eq!(depth, f64::from(dimensions().slab_depth));
        let side = span(2, Vec2::Y * 10., Vec2::ZERO, 151.);
        let mut below = span(3, -Vec2::Y * 10., Vec2::ZERO, 144.);
        below.road.width = 3.;
        let spans = [a, side, below];
        let crossings = Crossings::new(&spans);
        assert!(!clear(&a, &crossings, 1., 4.));
        assert!(clear(&a, &crossings, -1., 4.));
    }
}
