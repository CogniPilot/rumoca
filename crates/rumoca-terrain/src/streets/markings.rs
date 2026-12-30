//! Adapt connected survey chains and neighboring carriageways to StreetProfile.
use super::{Crossings, EDGE, Kind, Layer, Line, Span, YELLOW, raised, section, strip};
use crate::rules::{street_adjacent, street_marking};
use glam::Vec2;
#[cfg(terrain_survey)]
use std::collections::{BTreeMap, VecDeque};

// Propagate one distance coordinate across feature boundaries, in both
// directions from the first observed path. Splits and joins share a phase.
#[cfg(terrain_survey)]
pub(crate) fn stations(spans: &[Span]) -> Vec<f32> {
    let mut nodes = BTreeMap::new();
    let mut graph: BTreeMap<usize, Vec<_>> = BTreeMap::new();
    for path in spans.chunk_by(|a, b| a.road.id == b.road.id) {
        let first = path[0];
        let last = path.last().unwrap();
        let id = first.road.id;
        let length = last.distance + last.a.p.distance(last.b.p);
        for (p, d) in [(first.a.p, first.distance), (last.b.p, length)] {
            let key = p.to_array().map(|n| (n * 10.).round() as i32);
            let (other, station) = *nodes.entry((first.road.kind as u8, key)).or_insert((id, d));
            if id == other {
                continue;
            }
            graph.entry(id).or_default().push((other, d - station));
            graph.entry(other).or_default().push((id, station - d));
        }
    }
    let mut offsets = BTreeMap::new();
    for &start in graph.keys() {
        if offsets.contains_key(&start) {
            continue;
        }
        let mut queue = VecDeque::from([(start, 0.)]);
        while let Some((i, s)) = queue.pop_front() {
            let std::collections::btree_map::Entry::Vacant(entry) = offsets.entry(i) else {
                continue;
            };
            entry.insert(s);
            queue.extend(graph[&i].iter().map(|&(j, d)| (j, s + d)));
        }
    }
    spans
        .iter()
        .map(|s| s.distance + offsets.get(&s.road.id).copied().unwrap_or_default())
        .collect()
}

#[derive(Default)]
struct Neighbor {
    paired: f64,
    overlap: f64,
}

fn transverse(s: &Span, p: Vec2, axis: Vec2) -> Option<(f32, f32)> {
    let d = s.b.p - s.a.p;
    let det = d.perp_dot(axis);
    if det == 0. {
        return None;
    }
    let t = (p - s.a.p).perp_dot(axis) / det;
    if !(0. ..=1.).contains(&t) {
        return None;
    }
    let q = s.a.p + t * d;
    let h = s.a.height() + t * (s.b.height() - s.a.height());
    Some(((q - p).dot(axis), h))
}

fn neighbor(span: &Span, crossings: &Crossings, side: f32) -> Neighbor {
    let mut result = Neighbor::default();
    if !span.road.oneway && !matches!(span.road.kind, Kind::Motorway | Kind::Ramp) {
        return result;
    }
    let p = span.a.p.midpoint(span.b.p);
    let dir = (span.b.p - span.a.p).normalize();
    let height = (span.a.height() + span.b.height()) * 0.5;
    for other in crossings.at(p).filter(|s| s.road.id != span.road.id) {
        let Some((gap, h)) = transverse(other, p, dir.perp() * side) else {
            continue;
        };
        if gap <= 0. {
            continue;
        }
        let cosine = dir.dot((other.b.p - other.a.p).normalize());
        let [paired, overlap] = street_adjacent::evaluate([
            span.road.kind.profile_code(),
            other.road.kind.profile_code(),
            span.road.width.into(),
            other.road.width.into(),
            gap.into(),
            cosine.into(),
            (height - h).into(),
        ]);
        if paired > 0. && (result.paired == 0. || paired < result.paired) {
            result.paired = paired;
        }
        result.overlap = result.overlap.max(overlap);
    }
    result
}

fn sample(span: &Span, side: f32, near: Neighbor, junction: bool, station: f32) -> [f32; 9] {
    street_marking::evaluate([
        span.road.kind.profile_code(),
        span.road.width.into(),
        side.into(),
        near.paired,
        near.overlap,
        junction.into(),
        station.into(),
        span.a.p.distance(span.b.p).into(),
        span.road.oneway.into(),
        span.road.lanes as f64,
    ])
    .map(|n| n as f32)
}

pub(crate) fn draw(
    span: &Span,
    crossings: &Crossings,
    layer: &mut Layer,
    [left, right]: [Line; 2],
    side: f32,
    junction: bool,
    station: f32,
) {
    let near = neighbor(span, crossings, side);
    let [
        shoulder,
        yellow,
        center,
        divider,
        dash_yellow,
        from,
        to,
        radius,
        lift,
    ] = sample(span, side, near, junction, station);
    let mut stripe = |offset: f32, tint: f32, a: f32, b: f32| {
        if offset < 0. || b <= a {
            return;
        }
        let w = span.road.width;
        let distance = if side > 0. { offset } else { w - offset };
        let line = |d| section(raised(super::between(left, right, d / w), lift), a, b);
        let color = if tint > 0. { YELLOW } else { EDGE };
        strip(
            layer,
            color,
            line(distance - radius),
            line(distance + radius),
        );
    };
    stripe(shoulder, yellow, 0., 1.);
    stripe(center, 1., 0., 1.);
    stripe(divider, dash_yellow, from, to);
}

#[cfg(test)]
mod tests {
    use super::super::{Roadway, Station};
    use super::*;

    fn highway(id: usize, start: Vec2, end: Vec2) -> Span {
        let station = |p| Station {
            p,
            normal: (end - start).normalize().perp(),
            ground: 217.,
            grade: None,
            fill: false,
        };
        Span {
            a: station(start),
            b: station(end),
            road: Roadway {
                oneway: false,
                lanes: 0,
                bridge: false,
                id,
                kind: Kind::Motorway,
                width: 6.7,
                level: 0,
            },
            distance: 0.,
        }
    }

    #[test]
    fn merging_opposing_carriageways_keep_only_the_outer_shoulders() {
        let mut a = highway(0, Vec2::ZERO, Vec2::Y * 3.);
        let mut b = highway(1, Vec2::new(-7., 3.), Vec2::new(-7., 0.));
        for s in [&mut a, &mut b] {
            s.road.kind = Kind::Main;
            s.road.width = 3.85;
            s.road.oneway = true;
            s.road.lanes = 2;
        }
        let roads = [a, b];
        let map = Crossings::new(&roads);
        for s in &roads {
            let line = |side| sample(s, side, neighbor(s, &map, side), false, 0.);
            assert!(line(1.)[0] < 0.);
            assert!(line(-1.)[0] > 0.);
        }
    }

    #[test]
    fn one_way_dividers_follow_the_mapped_lane_count() {
        let mut s = highway(1, Vec2::ZERO, Vec2::X * 2.);
        s.road.oneway = true;
        let stripe = |s: &Span, side| sample(s, side, Neighbor::default(), false, 0.);
        s.road.lanes = 1;
        assert_eq!(stripe(&s, 1.)[2..5], [-1., -1., 0.]);
        s.road.lanes = 2;
        assert_eq!(stripe(&s, 1.)[2..5], [-1., 0., 0.]);
        assert_eq!(stripe(&s, -1.)[3], -1.);
        s.road.lanes = 3;
        let one = stripe(&s, 1.);
        let other = stripe(&s, -1.);
        assert!(one[3] > 0. && one[3] == other[3]);
        assert_eq!([one[1], other[1]], [1., 0.]);
    }

    #[test]
    fn physical_dashes_are_continuous_at_a_survey_split() {
        let a = highway(0, Vec2::ZERO, Vec2::X * 2.);
        let b = highway(1, a.b.p, Vec2::X * 5.);
        let [s, t] = stations(&[a, b]).try_into().unwrap();
        let [_, _, _, _, _, a0, a1, ..] = sample(&a, 1., Neighbor::default(), false, s);
        let [_, _, _, _, _, b0, b1, ..] = sample(&b, 1., Neighbor::default(), false, t);
        assert_eq!([a0, a1, b0], [0., 1., 0.]);
        assert!((2. + 3. * b1 - 3.05).abs() < 0.0001);
        // Survey identifiers need not increase in the travel direction.
        let phases = stations(&[b, a]);
        assert_eq!(phases[1] + 2., phases[0]);
        let [_, _, _, _, _, start, end, ..] = sample(&b, -1., Neighbor::default(), false, -1.);
        assert!((start - 1. / 3.).abs() < 0.0001 && end == 1.);
    }

    #[test]
    fn a_freeway_join_has_one_shared_divider_and_two_external_shoulders() {
        for (gap, expected) in [(2., 0), (5., 1), (8., 2)] {
            let a = highway(0, Vec2::ZERO, Vec2::Y * 3.);
            let b = highway(1, Vec2::X * gap, Vec2::X * gap + Vec2::Y * 3.);
            let roads = [a, b];
            let map = Crossings::new(&roads);
            let mut count = 0;
            for (span, side) in [(&a, -1.), (&b, 1.)] {
                let markings = |s| sample(span, s, neighbor(span, &map, s), true, 0.);
                let [paint, _, _, dash, ..] = markings(side);
                assert!(paint < 0.);
                count += usize::from(dash >= 0.);
                let [edge, yellow, _, outer, ..] = markings(-side);
                assert!(edge > outer && outer > 0. && edge < span.road.width - 1.);
                assert_eq!(yellow > 0., side < 0.);
            }
            assert_eq!(count, expected);
        }
    }

    #[test]
    fn unmarked_alleys_and_junctions_stay_clear_of_street_stripes() {
        let road = highway(0, Vec2::ZERO, Vec2::Y * 3.);
        let rule = |kind, junction| {
            let mut s = road;
            s.road.kind = kind;
            s.road.width = 4.3;
            sample(&s, 1., Neighbor::default(), junction, 0.)
        };
        let [_, _, _, dash, yellow, ..] = rule(Kind::Residential, false);
        assert!(dash >= 0. && yellow > 0.);
        for [edge, _, center, divider, ..] in [rule(Kind::Alley, false), rule(Kind::Main, true)] {
            assert!(edge < 0. && center < 0. && divider < 0.);
        }
    }
}
