//! Fit connected bridge runs, including mapped bridges over water with no
//! underlying road. Source way boundaries may fall in the middle of a span.
use super::{EXTENT, Grid, Kind, Network, Span, lattice};
use crate::rules::{road_approach, road_crown, road_cut, road_deck, street_profile};
use nalgebra::{SMatrix, SVector};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::OnceLock,
};

// Fit the output layer once. Modelica supplies the hidden activations,
// circular training curves and inference. No surveyed heights enter this fit.
fn weights() -> [f64; 5] {
    static W: OnceLock<[f64; 5]> = OnceLock::new();
    *W.get_or_init(|| {
        let mut gram = SMatrix::<f64, 5, 5>::zeros();
        let mut rhs = SVector::<f64, 5>::zeros();
        for i in 1..=600 {
            let draw = f64::from(i * 17 % 61) / 60.;
            let [a, b, c, d, e, y] = road_crown::evaluate([f64::from(i), draw]);
            let h = SVector::<f64, 5>::from([a, b, c, d, e]);
            gram += h * h.transpose();
            rhs += h * y;
        }
        gram.cholesky()
            .expect("independent camber features")
            .solve(&rhs)
            .into()
    })
}

type Links = BTreeMap<usize, Vec<(usize, f32)>>;

fn approach(graph: &Network, mut end: usize, mut prev: usize, limit: f64) -> f64 {
    let mut height = f64::from(graph.heights[end]);
    let mut travel = 0.;
    while let [a, b] = graph.nodes[end].as_slice() {
        let &(next, d) = if a.0 == prev { b } else { a };
        travel += f64::from(d);
        let [value, search] =
            road_approach::evaluate([height, graph.heights[next].into(), travel, limit]);
        if travel > search {
            break;
        }
        height = value;
        (prev, end) = (end, next);
    }
    height
}

fn profile(graph: &mut Network, path: &[(usize, f64)]) {
    let &(tail, span) = path.last().unwrap();
    let [_, _, _, limit, ..] = street_profile::evaluate([0.; 7]);
    let first = approach(graph, path[0].0, path[1].0, limit);
    let last = approach(graph, tail, path[path.len() - 2].0, limit);
    let [a, b, c, d, e] = weights();
    for &(i, station) in path {
        let [level] = road_deck::evaluate([
            span,
            station,
            first,
            last,
            limit,
            graph.heights[i].into(),
            a,
            b,
            c,
            d,
            e,
        ]);
        graph.heights[i] = level as f32;
    }
}

fn run(graph: &mut Network, links: &Links) {
    let mut visited = BTreeSet::new();
    let ends = links.iter().filter(|(_, v)| v.len() != 2);
    for (head, next, d) in ends.flat_map(|(&key, v)| v.iter().map(move |&(next, d)| (key, next, d)))
    {
        if visited.contains(&(head, next)) {
            continue;
        }
        let mut path = vec![(head, 0.)];
        let (mut prev, mut here, mut distance) = (head, next, f64::from(d));
        loop {
            path.push((here, distance));
            visited.insert((here, prev));
            let [a, b] = links[&here].as_slice() else {
                break;
            };
            let &(dest, step) = if a.0 == prev { b } else { a };
            distance += f64::from(step);
            (prev, here) = (here, dest);
        }
        profile(graph, &path);
    }
}

pub(super) fn fit(graph: &mut Network, spans: &[Span]) {
    let mut lines = [Links::new(), Links::new()];
    for (s, &[a, b]) in spans.iter().zip(&graph.edges) {
        if !s.road.bridge || !s.draped() {
            continue;
        }
        let links = &mut lines[usize::from(s.road.kind == Kind::Ramp)];
        let length = s.a.p.distance(s.b.p);
        links.entry(a).or_default().push((b, length));
        links.entry(b).or_default().push((a, length));
    }
    // Ramps inherit the fitted mainline elevation where their paths meet.
    for links in &lines {
        run(graph, links);
    }
}

pub(super) fn cut(grid: &mut Grid, spans: &mut [Span]) {
    let step = grid.size / EXTENT as f32;
    for span in spans.iter().filter(|s| s.road.bridge) {
        let delta = span.b.p - span.a.p;
        let axis = delta.normalize();
        let sample = |along, across, z| {
            road_cut::evaluate(
                [
                    along,
                    across,
                    delta.length(),
                    span.road.width,
                    step,
                    span.a.height(),
                    span.b.height(),
                    z,
                ]
                .map(f64::from),
            )
        };
        let [radius, _] = sample(0., 0., 0.);
        lattice(
            grid.size,
            span.a.p.midpoint(span.b.p),
            radius as f32,
            |k, d| {
                let [_, level] = sample(axis.dot(d), axis.perp_dot(d), grid.z[k]);
                grid.z[k] = level as f32;
            },
        );
    }
    for s in spans {
        for st in [&mut s.a, &mut s.b] {
            st.ground = grid.at(st.p.x, -st.p.y);
        }
    }
}
