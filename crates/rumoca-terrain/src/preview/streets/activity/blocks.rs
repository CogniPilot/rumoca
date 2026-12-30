//! Follow the clockwise face of the at-grade street graph. A right turn
//! keeps the vehicle on its half of the road and avoids a scripted U-turn.
use super::{Crossings, Kind, Pathway, Section, Span, usable};
use geo::{LineString, Simplify};
use glam::Vec2;
use std::collections::{BTreeMap, BTreeSet};

// Weld independent centreline intersections at decimetre precision.
type Node = (i32, i32);
type Graph = BTreeMap<Node, BTreeMap<Node, bool>>;
fn key(p: Vec2) -> Node {
    ((p.x * 10.).round() as i32, (p.y * 10.).round() as i32)
}
fn position((x, y): Node) -> Vec2 {
    Vec2::new(x as f32, y as f32) * 0.1
}

fn cuts(span: &Span, crossings: &Crossings) -> Vec<Node> {
    let a = span.a.p;
    let d = span.b.p - a;
    let mut points = vec![a, span.b.p];
    for other in crossings.at(a) {
        if !usable(other) || other.road.id == span.road.id {
            continue;
        }
        let v = other.b.p - other.a.p;
        let det = d.perp_dot(v);
        if det.abs() < 0.0001 {
            continue;
        }
        let q = other.a.p - a;
        let (s, t) = (q.perp_dot(v) / det, q.perp_dot(d) / det);
        if (0.0..=1.0).contains(&s) && (0.0..=1.0).contains(&t) {
            points.push(a + s * d);
        }
    }
    points.sort_by(|p, q| (*p - a).dot(d).total_cmp(&(*q - a).dot(d)));
    points.into_iter().map(key).collect()
}

fn graph(spans: &[Span], crossings: &Crossings) -> Graph {
    let mut graph = Graph::new();
    for span in spans.iter().filter(|s| usable(s)) {
        let main = span.road.kind == Kind::Main;
        for &[a, b] in cuts(span, crossings).array_windows() {
            if a != b {
                graph.entry(a).or_default().insert(b, main);
                graph.entry(b).or_default().insert(a, main);
            }
        }
    }
    graph
}

fn trace(
    graph: &Graph,
    seen: &mut BTreeSet<(Node, Node)>,
    first: (Node, Node),
) -> Option<(Vec<Vec2>, f64)> {
    let (mut a, mut b) = first;
    let mut ring = Vec::new();
    let (mut area, mut major, mut length) = (0., 0., 0.);
    while seen.insert((a, b)) {
        let (p, q) = (position(a), position(b));
        ring.push(p.to_array());
        let edge = q - p;
        area += p.perp_dot(q);
        length += edge.length();
        if graph[&a][&b] {
            major += edge.length();
        }
        let turn = |&n: &Node| {
            if n == a {
                return f32::INFINITY;
            }
            let out = position(n) - q;
            (-edge)
                .perp_dot(out)
                .atan2((-edge).dot(out))
                .rem_euclid(std::f32::consts::TAU)
        };
        let next = *graph[&b]
            .keys()
            .min_by(|&x, &y| turn(x).total_cmp(&turn(y)))?;
        (a, b) = (b, next);
    }
    if (a, b) != first || area >= 0. || ring.len() < 3 {
        return None;
    }
    ring.push(ring[0]);
    let mut simple = LineString::from(ring).simplify(0.24).0;
    simple.pop();
    Some((
        simple.into_iter().map(|p| Vec2::new(p.x, p.y)).collect(),
        f64::from(major / length),
    ))
}

fn lane(ring: &[Vec2], section: &Section) -> Option<Vec<Vec2>> {
    let n = ring.len();
    if n < 3 {
        return None;
    }
    let mut bends = Vec::with_capacity(n);
    for (i, &p) in ring.iter().enumerate() {
        let incoming = (p - ring[(i + n - 1) % n]).try_normalize()?;
        let outgoing = (ring[(i + 1) % n] - p).try_normalize()?;
        let cos = incoming.dot(outgoing);
        if cos < -0.6 {
            return None;
        }
        let q = p - (incoming + outgoing).perp() * (section.lane / (1. + cos));
        bends.push(q);
    }
    let mut points = Vec::new();
    for (i, &p) in bends.iter().enumerate() {
        let before = bends[(i + n - 1) % n] - p;
        let after = bends[(i + 1) % n] - p;
        let trim = section.turn.min(0.44 * before.length().min(after.length()));
        let start = p + trim * before.try_normalize()?;
        let end = p + trim * after.try_normalize()?;
        for step in 0..=6 {
            let t = step as f32 / 6.;
            points.push(start.lerp(p, t).lerp(p.lerp(end, t), t));
        }
    }
    points.push(points[0]);
    Some(points)
}

pub(super) fn cars(spans: &[Span], crossings: &Crossings, section: &Section) -> Vec<Pathway> {
    let graph = graph(spans, crossings);
    let mut seen = BTreeSet::new();
    let mut paths = vec![];
    for (&start, adjacent) in &graph {
        for &end in adjacent.keys() {
            if let Some((ring, main)) = trace(&graph, &mut seen, (start, end))
                && let Some(points) = lane(&ring, section)
            {
                paths.push(Pathway {
                    walk: false,
                    main,
                    points,
                });
            }
        }
    }
    paths
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn clockwise_street_block_yields_one_closed_right_lane_loop() {
        let mut graph = Graph::new();
        let square = [(0, 0), (0, 800), (800, 800), (800, 0), (0, 0)];
        for &[a, b] in square.array_windows() {
            graph.entry(a).or_default().insert(b, true);
            graph.entry(b).or_default().insert(a, true);
        }
        let mut seen = BTreeSet::new();
        let (ring, arterial) = trace(&graph, &mut seen, (square[0], square[1])).unwrap();
        assert_eq!(arterial, 1.);
        let path = lane(&ring, &Section::at(4.3)).unwrap();
        assert_eq!(path.first(), path.last());
        assert!(
            path.iter()
                .all(|p| p.min_element() > 1.5 && p.max_element() < 78.5)
        );
        assert!(trace(&graph, &mut seen, (square[1], square[0])).is_none());
    }
}
