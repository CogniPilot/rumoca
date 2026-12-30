//! Resolve sidewalk coverage and pedestrian crossings from the same road
//! and footpath axes in the page halo. All distances follow the source way.
use super::{Crossings, Kind, Roadway, Span, dimensions};
use crate::{
    geodata::{Map, Way},
    rules::{road_crosswalk, road_walk},
};
use glam::Vec2;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Copy)]
struct Access {
    left: bool,
    right: bool,
    infer: bool,
    mapped: bool,
}

impl Access {
    fn new(road: Roadway, ring: bool, leg: bool, tags: [f64; 2]) -> Self {
        let [left, right, infer, mapped] = road_walk::evaluate([
            road.kind.profile_code(),
            road.oneway.into(),
            ring.into(),
            leg.into(),
            tags[0],
            tags[1],
        ])
        .map(|n| n > 0.);
        Self {
            left,
            right,
            infer,
            mapped,
        }
    }
}

fn tags(way: &Way) -> [f64; 2] {
    let value = |name| way.tags.get(name).map(String::as_str);
    let mut sides = [("sidewalk:left", "left"), ("sidewalk:right", "right")].map(|(name, side)| {
        match value(name)
            .or_else(|| value("sidewalk:both"))
            .or_else(|| value("sidewalk"))
        {
            Some("both" | "yes") => 1.,
            Some("none" | "no" | "separate") => -1.,
            Some(s @ ("left" | "right")) => {
                if side == s {
                    1.
                } else {
                    -1.
                }
            }
            _ => 0.,
        }
    });
    if value("oneway") == Some("-1") {
        sides.reverse()
    }
    sides
}

#[derive(Default)]
pub(super) struct Layout {
    access: BTreeMap<usize, Access>,
    stripes: BTreeMap<usize, Vec<(f32, f32)>>,
}

impl Layout {
    pub(super) fn configure(&mut self, map: &Map, spans: &[Span]) {
        let ring = |id: usize| {
            map.elements[id]
                .tags
                .get("junction")
                .is_some_and(|s| matches!(s.as_str(), "roundabout" | "circular"))
        };
        let key = |p: Vec2| p.to_array().map(|x| (10. * x).round() as i32);
        let nodes: BTreeSet<_> = spans
            .iter()
            .filter(|s| ring(s.road.id))
            .flat_map(|s| [key(s.a.p), key(s.b.p)])
            .collect();
        for way in spans.chunk_by(|a, b| a.road.id == b.road.id) {
            let road = way[0].road;
            let leg = way
                .iter()
                .any(|s| nodes.contains(&key(s.a.p)) || nodes.contains(&key(s.b.p)));
            self.access.insert(
                road.id,
                Access::new(road, ring(road.id), leg, tags(&map.elements[road.id])),
            );
        }
    }

    fn access(&self, road: Roadway) -> Access {
        self.access
            .get(&road.id)
            .copied()
            .unwrap_or_else(|| Access::new(road, false, false, [0.; 2]))
    }

    pub(super) fn sidewalk(&self, road: Roadway, side: f32) -> bool {
        let access = self.access(road);
        if side > 0. { access.left } else { access.right }
    }

    // Intersect the full metric paint interval with the draped ribbon.
    // A zebra can straddle a subdivision or land exactly on a path vertex.
    pub(super) fn stripe(&self, span: &Span) -> Option<[f32; 2]> {
        let length = span.a.p.distance(span.b.p);
        self.stripes
            .get(&span.road.id)?
            .iter()
            .find_map(|&(at, r)| {
                let start = ((at - r - span.distance) / length).max(0.);
                let end = ((at + r - span.distance) / length).min(1.);
                (start < end).then_some([start, end])
            })
    }
}

// Return signed distance on the first axis and the angle's cosine if the
// infinite first line meets the finite second segment.
fn intersection(p: Vec2, axis: Vec2, a: Vec2, b: Vec2) -> Option<(f32, f32)> {
    let delta = b - a;
    let determinant = axis.perp_dot(delta);
    if determinant.abs() < 1e-5 {
        return None;
    }
    let relative = a - p;
    let u = relative.perp_dot(axis) / determinant;
    if !(-1e-5..=1.00001).contains(&u) {
        return None;
    }
    Some((
        relative.perp_dot(delta) / determinant,
        axis.dot(delta.normalize()),
    ))
}

impl Crossings<'_> {
    pub(super) fn record_path(&mut self, points: &[Vec2], level: i32) {
        let mut hits = Vec::new();
        for &[a, b] in points.array_windows() {
            // Query the spatial buckets along long paths without changing
            // the original intersection or depending on their tessellation.
            let count = (a.distance(b) / 16.).ceil() as usize;
            for i in 0..count {
                let p = a.lerp(b, (i as f32 + 0.5) / count as f32);
                for s in self.at(p) {
                    if !s.draped() || s.road.level != level || !self.1.access(s.road).mapped {
                        continue;
                    }
                    let axis = s.b.p - s.a.p;
                    let Some((t, cos)) = intersection(s.a.p, axis.normalize(), a, b) else {
                        continue;
                    };
                    if !(-1e-4..=axis.length() + 1e-4).contains(&t) {
                        continue;
                    }
                    let [_, half, accepted] =
                        road_crosswalk::evaluate([1., cos.into(), s.road.width.into(), 0.]);
                    if accepted > 0. {
                        hits.push((s.road.id, s.distance + t, half as f32));
                    }
                }
            }
        }
        for (id, at, half) in hits {
            let row = self.1.stripes.entry(id).or_default();
            if row.iter().all(|&(x, r)| (at - x).abs() > r + half) {
                row.push((at, half));
            }
        }
    }

    // With no path evidence use a single setback on a two-way approach.
    // A nearby street that turns away before meeting our axis is not a junction.
    pub(crate) fn approach(&self, span: &Span) -> Option<f32> {
        let d = span.b.p - span.a.p;
        let length = d.length();
        if length < 2. || !self.1.access(span.road).infer {
            return None;
        }
        let mid = span.a.p.midpoint(span.b.p);
        self.at(mid).find_map(|s| {
            if s.road.id == span.road.id
                || !self.1.access(s.road).infer
                || (span.road.kind != Kind::Main && s.road.kind != Kind::Main)
            {
                return None;
            }
            let (travel, cos) = intersection(span.a.p, d / length, s.a.p, s.b.p)?;
            let [setback, _, accepted] = road_crosswalk::evaluate([
                0.,
                cos.into(),
                span.road.width.into(),
                s.road.width.into(),
            ]);
            let sign = if travel < 0. { 1. } else { -1. };
            let target = travel + sign * setback as f32;
            if accepted == 0. || !(0. ..length).contains(&target) {
                return None;
            }
            if self.1.stripes.get(&span.road.id).is_some_and(|row| {
                row.iter()
                    .any(|&(x, _)| (x - span.distance - travel).abs() < 2. * setback as f32)
            }) {
                return None;
            }
            let here = if sign > 0. { span.a } else { span.b };
            span.intersects(s, here.p, here.height(), setback as f32)
                .then_some(sign)
        })
    }
}

// Parametric clip against the actual mitered road polygon, rather than a
// radius around each endpoint that would punch holes in continuous walks.
fn clip(s: &Span, a: Vec2, b: Vec2) -> Option<[f32; 2]> {
    let x = s.a.normal * s.road.width;
    let y = s.b.normal * s.road.width;
    let corners = [s.a.p - x, s.b.p - y, s.b.p + y, s.a.p + x, s.a.p - x];
    let (mut start, mut end) = (0_f32, 1_f32);
    for &[p, q] in corners.array_windows() {
        let edge = q - p;
        let aa = edge.perp_dot(a - p);
        let bb = edge.perp_dot(b - p);
        if aa < 0. && bb < 0. {
            return None;
        }
        if aa < 0. {
            start = start.max(aa / (aa - bb));
        }
        if bb < 0. {
            end = end.min(aa / (aa - bb));
        }
    }
    (start < end).then_some([start, end])
}

pub(super) fn sections(
    span: &Span,
    crossings: &Crossings,
    side: f32,
    mut emit: impl FnMut([f32; 2]),
) {
    let offset = (span.road.width + dimensions().walk_width * 0.5) * side;
    let [a, b] = [span.a, span.b].map(|s| s.p + offset * s.normal);
    let mid = a.midpoint(b);
    let height = (span.a.height() + span.b.height()) * 0.5;
    let mut blocked = Vec::new();
    for s in crossings.at(mid) {
        if !span.intersects(s, mid, height, a.distance(b) * 0.5 + 1.) {
            continue;
        }
        if let Some(range) = clip(s, a, b) {
            blocked.push(range);
        }
    }
    blocked.sort_by(|u, v| u[0].total_cmp(&v[0]));
    let mut at = 0_f32;
    for [start, end] in blocked {
        if start > at + 1e-4 {
            emit([at, start]);
        }
        at = at.max(end);
    }
    if at < 1. - 1e-4 {
        emit([at, 1.]);
    }
}

#[cfg(test)]
mod tests {
    use super::super::{Station, decks};
    use super::*;
    use serde_json::json;

    fn span(id: usize, a: Vec2, b: Vec2) -> Span {
        let station = |p| Station {
            p,
            normal: (b - a).normalize().perp(),
            ground: 100.,
            fill: false,
            grade: None,
        };
        Span {
            a: station(a),
            b: station(b),
            distance: 0.,
            road: Roadway {
                id,
                kind: Kind::Main,
                width: 4.,
                lanes: 2,
                oneway: false,
                bridge: false,
                level: 0,
            },
        }
    }

    #[test]
    fn zebra_follows_mapped_path_across_approach_but_never_across_the_ring() {
        let map: Map = serde_json::from_value(json!({"elements":[
            {"id": 1, "tags":{"junction":"roundabout"}},
            {"id": 2, "tags":{"oneway":"yes"}}
        ]}))
        .unwrap();
        let mut streets = [
            span(0, Vec2::ZERO, Vec2::Y * 3.),
            span(1, Vec2::ZERO, Vec2::X * 3.),
            span(1, Vec2::X * 6., Vec2::X * 9.),
            span(1, Vec2::X * 9., Vec2::X * 12.),
        ];
        for s in &mut streets {
            s.road.oneway = true;
            s.distance = s.a.p.x;
        }
        let mut index = Crossings::new(&streets);
        index.1.configure(&map, &streets);
        assert_eq!(index.approach(&streets[2]), None);
        assert!(!index.1.sidewalk(streets[0].road, 1.));
        assert!(!index.1.sidewalk(streets[1].road, -1.));
        let path = [
            Vec2::new(-4., 2.),
            Vec2::new(9., 2.),
            Vec2::new(9., 0.),
            Vec2::new(9., -6.),
        ];
        index.record_path(&path, 1);
        assert!(index.1.stripes.is_empty());
        index.record_path(&path, 0);
        assert_eq!(index.1.stripes.len(), 1);
        assert_eq!(index.1.stripes[&1].len(), 1);
        let [left, a] = index.1.stripe(&streets[2]).unwrap();
        let [b, right] = index.1.stripe(&streets[3]).unwrap();
        assert!(a == 1. && b == 0. && (left - 0.6).abs() < 1e-5 && (right - 0.4).abs() < 1e-5);
    }

    #[test]
    fn sidewalk_ends_on_a_cross_street_and_continues_across_way_splits() {
        let mut streets = [
            span(0, Vec2::X * 3., Vec2::X * 6.),
            span(1, Vec2::Y * 4., Vec2::Y * 7.),
            span(2, Vec2::X * 6., Vec2::new(9., 0.)),
        ];
        decks::weld(&mut streets);
        assert_eq!(streets[0].b.normal, streets[2].a.normal);
        let index = Crossings::new(&streets);
        let mut kept = Vec::new();
        sections(&streets[0], &index, 1., |part| kept.push(part));
        assert_eq!(kept, [[1. / 3., 1.]]);
        kept.clear();
        sections(&streets[0], &index, -1., |part| kept.push(part));
        assert_eq!(kept, [[0., 1.]]);
    }

    #[test]
    fn separately_drawn_walk_and_reversed_osm_direction() {
        let way: Way = serde_json::from_value(json!({"id": 1,
            "tags":{"sidewalk":"both","sidewalk:right":"separate","oneway":"-1"}}))
        .unwrap();
        assert_eq!(tags(&way), [-1., 1.]);
    }
}
