//! Condition the common ground mesh and fit only unprofiled bridges. All
//! heights and distances here are in metres. These are visual estimates.
mod bridge;
use super::{Grid, Kind, Span, Station, cell};
use crate::{
    preview::surface::{EXTENT, STEP},
    rules::{street_bed, street_crossing, street_ease, street_filter, street_profile},
};
use glam::Vec2;
use std::collections::{BTreeMap, BTreeSet, VecDeque};

#[derive(Clone, Copy)]
struct Crossing {
    top: usize,
    low: usize,
    center: Vec2,
    half: f32,
}

fn crossing(top: &Span, low: &Span, ends: &BTreeMap<usize, [Vec2; 2]>) -> Option<(Vec2, f32)> {
    if top.road.id == low.road.id {
        return None;
    }
    let a = top.b.p - top.a.p;
    let b = low.b.p - low.a.p;
    let det = a.perp_dot(b);
    if det == 0. {
        return None;
    }
    let d = low.a.p - top.a.p;
    let (u, v) = (d.perp_dot(b) / det, d.perp_dot(a) / det);
    if !(0. ..=1.).contains(&u) || !(0. ..=1.).contains(&v) {
        return None;
    }
    let center = top.a.p + a * u;
    let to_end = |s: &Span| {
        let [p, q] = ends[&s.road.id];
        f64::from(center.distance(p).min(center.distance(q)))
    };
    let norm = a.length() * b.length();
    let [accepted, plateau] = street_crossing::evaluate([
        top.road.level.into(),
        low.road.level.into(),
        top.road.kind.profile_code(),
        low.road.kind.profile_code(),
        low.draped().into(),
        (det.abs() / norm).into(),
        (a.dot(b).abs() / norm).into(),
        top.road.width.into(),
        low.road.width.into(),
        to_end(top),
        to_end(low),
    ]);
    (accepted > 0.).then_some((center, plateau as f32))
}

fn candidates(spans: &[Span]) -> Vec<Crossing> {
    let mut ends = BTreeMap::new();
    for path in spans.chunk_by(|a, b| a.road.id == b.road.id) {
        ends.insert(path[0].road.id, [path[0].a.p, path.last().unwrap().b.p]);
    }
    let mut cells = BTreeMap::new();
    for (i, s) in spans.iter().enumerate() {
        cells
            .entry(cell(s.a.p.midpoint(s.b.p)))
            .or_insert_with(Vec::new)
            .push(i);
    }
    let mut hits = Vec::new();
    for (top, s) in spans.iter().enumerate().filter(|(_, s)| s.draped()) {
        let (x, y) = cell(s.a.p.midpoint(s.b.p));
        let keys = (x - 1..=x + 1).flat_map(|i| (y - 1..=y + 1).map(move |j| (i, j)));
        for &low in keys.filter_map(|k| cells.get(&k)).flatten() {
            let Some((center, half)) = crossing(s, &spans[low], &ends) else {
                continue;
            };
            hits.push(Crossing {
                top,
                low,
                center,
                half,
            });
        }
    }
    hits.sort_by_key(|h| spans[h.top].road.level);
    hits
}

fn height(s: &Span, st: Station, grid: &Grid, spacing: f32) -> f32 {
    let axis = (s.b.p - s.a.p).normalize();
    let samples = [0., -1., 1., -2., 2., -3., 3.].map(|offset| {
        let p = st.p + axis * (offset * spacing);
        f64::from(grid.at(p.x, -p.y))
    });
    let [level] = street_filter::evaluate(samples);
    level as f32
}

#[derive(Default, Clone, Copy)]
struct Bed {
    value: f32,
    weight: f32,
    alpha: f32,
}

fn bed_sample(values: &mut [Bed], grid: &Grid, s: &Span, st: Station) {
    let step = grid.size / EXTENT as f32;
    let length = s.a.p.distance(s.b.p);
    let sample = |along: f32, across: f32| {
        street_bed::evaluate([
            s.road.kind.profile_code(),
            step.into(),
            s.road.width.into(),
            length.into(),
            along.into(),
            across.into(),
        ])
        .map(|n| n as f32)
    };
    let [spacing, r, ..] = sample(0., 0.);
    let p = st.p;
    let h = height(s, st, grid, spacing);
    let n = st.normal.normalize_or_zero();
    lattice(grid.size, p, r, |k, delta| {
        let [_, _, alpha, w] = sample(delta.dot(n.perp()), delta.dot(n));
        let v = &mut values[k];
        v.weight += w;
        v.value += h * w;
        v.alpha = v.alpha.max(alpha);
    });
}

fn lattice(size: f32, p: Vec2, r: f32, mut visit: impl FnMut(usize, Vec2)) {
    let step = size / EXTENT as f32;
    let row = |y: f32| ((0.5 * size + y) / step).clamp(0., EXTENT as f32).round() as usize;
    for j in row(-p.y - r)..=row(-p.y + r) {
        for i in row(p.x - r)..=row(p.x + r) {
            let q = Vec2::new(i as f32 * step - size * 0.5, size * 0.5 - j as f32 * step);
            visit(j * STEP + i, q - p);
        }
    }
}

fn grade_bed(grid: &mut Grid, spans: &[Span], hits: &[Crossing]) {
    let raised: BTreeSet<_> = hits.iter().map(|h| spans[h.top].road.id).collect();
    let mut values = vec![Bed::default(); grid.z.len()];
    for path in spans.chunk_by(|a, b| a.road.id == b.road.id) {
        if !path[0].draped() || path[0].road.bridge || raised.contains(&path[0].road.id) {
            continue;
        }
        for s in path {
            bed_sample(&mut values, grid, s, s.a);
        }
        let end = path.last().unwrap();
        bed_sample(&mut values, grid, end, end.b);
    }
    for (z, v) in grid.z.iter_mut().zip(values) {
        if v.weight > 0. {
            *z += (v.value / v.weight - *z) * v.alpha;
        }
    }
}

// Extend the approaches along connected centerlines, independently of where
// the GIS split a street into source features. Never weld an interior crossing.
#[derive(Default)]
struct Network {
    nodes: Vec<Vec<(usize, f32)>>,
    edges: Vec<[usize; 2]>,
    ends: BTreeMap<[i32; 2], usize>,
    heights: Vec<f32>,
    bridge: Vec<bool>,
}

impl Network {
    fn node(&mut self, st: Station, end: bool) -> usize {
        let key = st.p.to_array().map(|v| (v * 10.).round() as i32);
        if end && let Some(&i) = self.ends.get(&key) {
            return i;
        }
        let i = self.nodes.len();
        self.nodes.push(Vec::new());
        self.heights.push(st.height());
        self.bridge.push(false);
        if end {
            self.ends.insert(key, i);
        }
        i
    }

    fn build(spans: &[Span]) -> Self {
        let mut graph = Self::default();
        let connected =
            |a: &Span, b: &Span| a.road.id == b.road.id && a.b.p.distance_squared(b.a.p) < 0.001;
        for path in spans.chunk_by(connected) {
            let draped = path[0].draped();
            let mut a = graph.node(path[0].a, draped);
            for (i, s) in path.iter().enumerate() {
                let b = graph.node(s.b, draped && i + 1 == path.len());
                let len = s.a.p.distance(s.b.p);
                graph.nodes[a].push((b, len));
                graph.nodes[b].push((a, len));
                graph.edges.push([a, b]);
                graph.bridge[a] |= draped && s.road.bridge;
                graph.bridge[b] |= draped && s.road.bridge;
                a = b;
            }
        }
        graph
    }

    fn lower_height(&self, index: usize) -> f32 {
        let [a, b] = self.edges[index];
        self.heights[a].max(self.heights[b])
    }

    // Bound slopes even where a steep terrain return meets the toe of a
    // ramp. Propagate towards lower neighbours only, never cutting clearance.
    fn limit_grade(&mut self, base: &[f32]) {
        let mut queue: VecDeque<_> = self
            .heights
            .iter()
            .enumerate()
            .filter(|&(i, &h)| self.bridge[i] || h > base[i])
            .map(|(i, _)| i)
            .collect();
        while let Some(i) = queue.pop_front() {
            self.extend_grade(i, &mut queue);
        }
    }

    fn extend_grade(&mut self, i: usize, queue: &mut VecDeque<usize>) {
        for &(j, len) in &self.nodes[i] {
            let (high, low) = if self.heights[i] > self.heights[j] {
                (i, j)
            } else {
                (j, i)
            };
            let [_, _, limited, ..] = street_profile::evaluate([
                0.,
                0.,
                0.,
                0.,
                self.heights[low].into(),
                self.heights[high].into(),
                len.into(),
            ]);
            let target = limited as f32;
            if target > self.heights[low] {
                self.heights[low] = target;
                queue.push_back(low);
            }
        }
    }

    fn raise(&mut self, hit: &Crossing, span: &Span, ground: f32) {
        let lower = self.lower_height(hit.low);
        let [a, b] = self.edges[hit.top];
        let mut distance = vec![f32::INFINITY; self.nodes.len()];
        distance[a] = span.a.p.distance(hit.center);
        distance[b] = span.b.p.distance(hit.center);
        let mut queue = VecDeque::from([a, b]);
        while let Some(i) = queue.pop_front() {
            let [deck, active, ..] = street_profile::evaluate([
                lower.into(),
                ground.into(),
                distance[i].into(),
                hit.half.into(),
                self.heights[i].into(),
                0.,
                0.,
            ]);
            if active == 0. {
                continue;
            }
            self.heights[i] = deck as f32;
            self.discover(i, &mut distance, &mut queue);
        }
    }

    fn discover(&self, i: usize, distance: &mut [f32], queue: &mut VecDeque<usize>) {
        for &(j, len) in &self.nodes[i] {
            if distance[i] + len < distance[j] {
                distance[j] = distance[i] + len;
                queue.push_back(j);
            }
        }
    }

    // Work from one snapshot so both directions see identical neighbours.
    fn ease(&mut self, base: &[f32]) {
        let mut next = self.heights.clone();
        for (i, links) in self.nodes.iter().enumerate() {
            let [(a, u), (b, v)] = links.as_slice() else {
                continue;
            };
            let [smoothed] = street_ease::evaluate(
                [
                    self.heights[*a],
                    self.heights[i],
                    self.heights[*b],
                    *u,
                    *v,
                    base[*a],
                    base[*b],
                ]
                .map(f64::from),
            );
            next[i] = smoothed as f32;
        }
        self.heights = next;
    }
}

pub(super) fn fit(spans: &mut [Span], grid: &mut Grid) {
    let hits = candidates(spans);
    grade_bed(grid, spans, &hits);
    for s in spans.iter_mut() {
        for st in [&mut s.a, &mut s.b] {
            st.ground = grid.at(st.p.x, -st.p.y);
        }
    }
    let mut graph = Network::build(spans);
    let base = graph.heights.clone();
    for hit in &hits {
        graph.raise(hit, &spans[hit.top], grid.at(hit.center.x, -hit.center.y));
    }
    bridge::fit(&mut graph, spans);
    graph.limit_grade(&base);
    let [.., passes, threshold] = street_profile::evaluate([0.; 7]);
    for _ in 0..passes as usize {
        graph.ease(&base);
    }
    graph.limit_grade(&base);
    for (i, s) in spans.iter_mut().enumerate().filter(|(_, s)| s.draped()) {
        let [a, b] = graph.edges[i];
        for (st, k) in [(&mut s.a, a), (&mut s.b, b)] {
            if graph.bridge[k] || graph.heights[k] > base[k] + threshold as f32 {
                st.grade = Some(graph.heights[k]);
            }
        }
    }
    bridge::cut(grid, spans);
}

#[cfg(test)]
mod tests {
    use super::super::Roadway;
    use super::*;

    fn flat() -> Grid {
        Grid {
            size: 512.,
            z: vec![215.; STEP * STEP],
        }
    }

    fn path(id: usize, kind: Kind, level: i32, a: Vec2, b: Vec2) -> Vec<Span> {
        let normal = (b - a).normalize().perp();
        let length = a.distance(b);
        let steps = (length / 3.).ceil() as usize;
        let at = |i| Station {
            p: a.lerp(b, i as f32 / steps as f32),
            normal,
            fill: false,
            grade: None,
            ground: 215.,
        };
        let road = Roadway {
            oneway: false,
            lanes: 0,
            bridge: false,
            id,
            kind,
            level,
            width: 4.3,
        };
        (0..steps)
            .map(|i| Span {
                a: at(i),
                b: at(i + 1),
                road,
                distance: i as f32 * length / steps as f32,
            })
            .collect()
    }

    fn clearance(spans: &[Span], hit: &Crossing) -> f32 {
        let h = |s: &Span| {
            let t = s.a.p.distance(hit.center) / s.a.p.distance(s.b.p);
            s.a.height() * (1. - t) + s.b.height() * t
        };
        h(&spans[hit.top]) - h(&spans[hit.low])
    }

    #[test]
    fn tagged_bridge_fits_one_continuous_crest_across_splits_and_ramp() {
        let mut spans = path(0, Kind::Main, 1, -Vec2::X * 180., Vec2::ZERO);
        let split = spans.len();
        spans.extend(path(1, Kind::Main, 1, Vec2::ZERO, Vec2::X * 180.));
        let ramp = spans.len();
        spans.extend(path(2, Kind::Ramp, 1, Vec2::ZERO, Vec2::Y * 120.));
        for s in &mut spans {
            s.road.bridge = true;
        }
        let mut grid = flat();
        for (i, h) in grid.z.iter_mut().enumerate() {
            let distance = (i % STEP).abs_diff(256);
            if distance < 170 && (i / STEP).abs_diff(256) < 110 {
                *h -= 10.;
            }
        }
        fit(&mut spans, &mut grid);
        let crown = spans[split].a.height();
        assert!((217.5..220.).contains(&crown), "{crown}");
        assert_eq!(crown, spans[split - 1].b.height());
        assert_eq!(crown, spans[ramp].a.height());
        assert_eq!(spans[0].a.height(), 215.);
        assert_eq!(spans.last().unwrap().b.height(), 215.);
        for s in spans {
            assert!((s.a.height() - s.b.height()).abs() / s.a.p.distance(s.b.p) < 0.067);
        }
    }

    #[test]
    fn a_high_bank_cannot_poke_through_the_edge_of_a_bridge() {
        let mut spans = path(0, Kind::Main, 1, -Vec2::X * 40., Vec2::X * 40.);
        for s in &mut spans {
            s.road.bridge = true;
        }
        let mut grid = flat();
        grid.z[(256 + 4) * STEP + 256] = 218.;
        grid.z[(256 + 8) * STEP + 256] = 218.;
        fit(&mut spans, &mut grid);
        assert!(
            spans
                .iter()
                .all(|s| s.a.grade.is_some() && s.b.grade.is_some())
        );
        let deck = spans[spans.len() / 2];
        assert!(grid.at(0., 4.) <= deck.a.height().max(deck.b.height()));
        assert_eq!(grid.at(0., 8.), 218.);
    }

    #[test]
    fn overpass_begins_before_the_survey_split_and_never_loses_clearance() {
        let mut spans = path(0, Kind::Motorway, 0, -Vec2::X * 160., Vec2::X * 160.);
        let street = spans.len();
        for (i, [a, b]) in [[-180., -10.], [-10., 3.], [3., 180.]]
            .into_iter()
            .enumerate()
        {
            spans.extend(path(i + 1, Kind::Main, 0, Vec2::Y * a, Vec2::Y * b));
        }
        let hits = candidates(&spans);
        assert!(!hits.is_empty());
        fit(&mut spans, &mut flat());
        for h in &hits {
            assert!(clearance(&spans, h) > 6.59);
        }
        let upper = &spans[street..];
        assert!(upper[0].draped() && upper.last().unwrap().draped());
        for s in upper {
            let grade = (s.b.height() - s.a.height()).abs() / s.a.p.distance(s.b.p);
            assert!(grade < 0.067, "unexpected ramp grade {grade}");
        }
    }

    #[test]
    fn stacked_crossings_follow_the_raised_lower_deck() {
        let mut spans = Vec::new();
        for (i, axis) in [Vec2::X, Vec2::Y, Vec2::ONE].into_iter().enumerate() {
            spans.extend(path(
                i,
                Kind::Motorway,
                i as i32,
                axis * (-185.),
                axis * 185.,
            ));
        }
        let hits = candidates(&spans);
        fit(&mut spans, &mut flat());
        assert!(
            hits.iter()
                .any(|h| spans[h.top].road.id == 2 && spans[h.low].road.id == 1)
        );
        for h in &hits {
            assert!(clearance(&spans, h) > 6.59);
        }
    }

    #[test]
    fn road_bed_removes_spike_but_preserves_a_steady_grade() {
        let mut grid = flat();
        for (i, z) in grid.z.iter_mut().enumerate() {
            *z += ((i % STEP) as f32 - 256.) * 0.025;
        }
        grid.z[256 * STEP + 256] += 5.;
        let mut spans = path(0, Kind::Main, 0, -Vec2::X * 64., Vec2::X * 64.);
        fit(&mut spans, &mut grid);
        assert!((grid.at(0., 0.) - 215.).abs() < 0.1);
        assert!((grid.at(40., 0.) - 216.).abs() < 0.1);
    }

    #[test]
    #[ignore = "requires a baked Indianapolis survey manifest"]
    fn indianapolis_clearance() -> anyhow::Result<()> {
        use crate::preview::Manifest;
        let file = std::path::PathBuf::from(std::env::var("RUMOCA_TERRAIN_MANIFEST")?);
        let dir = file.parent().unwrap().join("objects");
        let pack: Manifest = serde_json::from_slice(&std::fs::read(file)?)?;
        let region = pack
            .regions
            .iter()
            .find(|r| r.site.name == "indianapolis")
            .unwrap();
        let [w, _, e, _] = region.site.bounds;
        let mut grid = Grid::new(region, &dir, ((e - w) * region.scale) as f32)?;
        let roads = serde_json::from_slice(&std::fs::read(dir.join(&region.roads))?)?;
        let mut spans = super::super::survey(roads, region, &grid, grid.size / 2.);
        let hits = candidates(&spans);
        // Remove the level hint on one genuine motorway crossing to exercise
        // the fallback on the same extracted centerlines, widths and heights.
        let crossing = hits
            .iter()
            .find(|h| {
                spans[h.top].road.kind == Kind::Main
                    && spans[h.low].road.kind == Kind::Motorway
                    && spans[h.low].road.level == 0
            })
            .unwrap();
        let id = spans[crossing.top].road.id;
        let mut unlabelled = spans.clone();
        for span in unlabelled.iter_mut().filter(|s| s.road.id == id) {
            span.road.level = 0;
        }
        assert!(
            candidates(&unlabelled)
                .iter()
                .any(|h| h.top == crossing.top && h.low == crossing.low)
        );
        let mut second = Grid::new(region, &dir, grid.size)?;
        fit(&mut unlabelled, &mut second);
        assert!(clearance(&unlabelled, crossing) > 6.);
        fit(&mut spans, &mut grid);
        let min = hits
            .iter()
            .map(|h| {
                let low = spans[h.low];
                if !low.draped() {
                    return clearance(&spans, h);
                }
                let u = low.a.p.distance(h.center) / low.a.p.distance(low.b.p);
                let center = low.a.height() * (1. - u) + low.b.height() * u;
                clearance(&spans, h) + center - grid.at(h.center.x, -h.center.y)
            })
            .fold(f32::INFINITY, f32::min);
        let max = spans
            .iter()
            .filter(|s| !s.draped())
            .map(|s| (s.a.height() - s.b.height()).abs() / s.a.p.distance(s.b.p))
            .fold(0., f32::max);
        eprintln!(
            "{} crossings, minimum separation {min:.3} m, maximum grade {max:.5}",
            hits.len()
        );
        assert!(min > 6.);
        let [_, _, _, limit, ..] = street_profile::evaluate([0.; 7]);
        assert!(max < limit as f32 + 0.001);
        Ok(())
    }

    #[test]
    fn shared_endpoints_remain_surface_junctions() {
        let mut spans = path(0, Kind::Motorway, 0, Vec2::X * (-100.), Vec2::ZERO);
        spans.extend(path(1, Kind::Main, 0, Vec2::ZERO, Vec2::Y * 100.));
        assert!(candidates(&spans).is_empty());
        fit(&mut spans, &mut flat());
        assert!(spans.iter().all(Span::draped));
    }
}
