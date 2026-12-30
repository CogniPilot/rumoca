// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Conservative support certificates for a fixed binary32 mesh. See
//! examples/benchmarks/microduck_training/support.md for the rounding proof.

use super::{ROUGH, Result};
use std::collections::BTreeMap;

const SIDE: usize = 256;
const CELLS: usize = 6 * SIDE * SIDE;
const DICTIONARY: usize = 24_576;
const STRIDE: usize = ROUGH.graph[0] + CELLS / 4 + DICTIONARY;
const BASE: i64 = 8192; // one-based IDs, zero reserved for an empty field
const DOT_ERROR: f64 = 1.0 / 4_194_304.0;
const CELL_PAD: f64 = 1.0 / 262_144.0;
const ROUND_PAD: f64 = 3e-14;

struct Hull<'a> {
    points: &'a [[f32; 3]],
    neighbors: Vec<&'a [i64]>,
}

impl<'a> Hull<'a> {
    fn new(vertices: &'a [f32], graph: &'a [i64]) -> Result<Self> {
        let count = graph[1..=ROUGH.vertices]
            .iter()
            .take_while(|&&v| v != 0)
            .count();
        if count == 0 || count >= BASE as usize || graph[0] != ROUGH.vertices as i64 + 2 {
            return Err("invalid support graph prefix".into());
        }
        let mut neighbors = Vec::with_capacity(count);
        for offsets in graph[..=count].windows(2) {
            let row = graph
                .get(usize::try_from(offsets[0])? - 1..usize::try_from(offsets[1])? - 1)
                .ok_or("invalid support row")?;
            if row.is_empty() || row.iter().any(|&id| id < 0 || id as usize >= count) {
                return Err("invalid support neighbor".into());
            }
            neighbors.push(row);
        }
        let (points, _) = vertices.as_chunks::<3>();
        Ok(Self {
            points: &points[..count],
            neighbors,
        })
    }

    fn cells(&self) -> Vec<i64> {
        let mut out = vec![0; CELLS];
        if self
            .points
            .iter()
            .flatten()
            .any(|x| !x.is_finite() || x.abs() > 1.0)
        {
            return out;
        }
        for (id, row) in self.neighbors.iter().enumerate() {
            let p = self.points[id].map(f64::from);
            let edges: Vec<_> = row
                .iter()
                .map(|&j| {
                    let q = self.points[j as usize].map(f64::from);
                    Edge::new(p, q)
                })
                .collect();
            for (chart, cells) in out
                .as_chunks_mut::<{ SIDE * SIDE }>()
                .0
                .iter_mut()
                .enumerate()
            {
                let planes: Vec<_> = edges.iter().map(|e| e.on_chart(chart)).collect();
                visit(cells, id as i64 + 1, &planes, 0, 0, SIDE);
            }
        }
        out
    }

    // Low bits correspond to AB, AC, BC, AD, BD, CD. Only mutual edges
    // permit a strict comparison to eliminate the smaller-score endpoint.
    fn certificate(&self, candidates: i64) -> i64 {
        if candidates <= 0 {
            return 0;
        }
        let mut ids = [0; 4];
        let mut word = candidates;
        let mut mask = 0;
        for j in 0..4 {
            if word == 0 {
                break;
            }
            let b = word % BASE - 1;
            for (i, &a) in ids[..j].iter().enumerate() {
                let mutual = self.neighbors[a as usize].contains(&b)
                    && self.neighbors[b as usize].contains(&a);
                mask |= i64::from(mutual) << (j * (j - 1) / 2 + i);
            }
            ids[j] = b;
            word /= BASE;
        }
        candidates * 64 + mask
    }

    fn append(&self, out: &mut Vec<i64>) {
        let mut map = BTreeMap::from([(0_i64, 0_i64)]);
        let mut words = vec![0; DICTIONARY];
        for row in self.cells().as_chunks::<4>().0 {
            let mut tag = 0;
            for (slot, &raw) in row.iter().enumerate() {
                let word = self.certificate(raw);
                let code = intern(&mut map, &mut words, word);
                tag |= code << (15 * slot);
            }
            out.push(tag);
        }
        out.extend(words);
    }
}

fn intern(map: &mut BTreeMap<i64, i64>, words: &mut [i64], word: i64) -> i64 {
    let next = map.len();
    match map.get(&word) {
        Some(&code) => code,
        None if next < words.len() => {
            map.insert(word, next as i64);
            words[next] = word;
            next as i64
        }
        None => 0, // dictionary overflow takes the complete walk
    }
}

struct Edge {
    delta: [f64; 3],
    error: f64,
}

impl Edge {
    fn new(p: [f64; 3], q: [f64; 3]) -> Self {
        let norm = |v: [f64; 3]| v[0].abs() + v[1].abs() + v[2].abs();
        Self {
            delta: std::array::from_fn(|i| q[i] - p[i]),
            error: (norm(p) + norm(q)) * DOT_ERROR + ROUND_PAD,
        }
    }

    fn on_chart(&self, chart: usize) -> Plane {
        let k = chart / 2;
        let x = self.delta[(k + 1) % 3];
        let y = self.delta[(k + 2) % 3];
        let norm = x.abs() + y.abs();
        let z = if chart.is_multiple_of(2) {
            self.delta[k]
        } else {
            -self.delta[k]
        };
        Plane {
            x,
            y,
            offset: z - self.error - norm * CELL_PAD,
            norm,
        }
    }
}

struct Plane {
    x: f64,
    y: f64,
    offset: f64,
    norm: f64,
}

// Reject a whole square only if one outgoing neighbor strictly dominates
// throughout the enlarged square. At a leaf, five candidates disable lookup.
fn visit(out: &mut [i64], id: i64, planes: &[Plane], x: usize, y: usize, size: usize) {
    let cx = (2 * x + size) as f64 / SIDE as f64 - 1.0;
    let cy = (2 * y + size) as f64 / SIDE as f64 - 1.0;
    let r = size as f64 / SIDE as f64;
    if planes
        .iter()
        .any(|p| cx * p.x + cy * p.y + p.offset > r * p.norm)
    {
        return;
    }
    if size == 1 {
        let cell = &mut out[x + SIDE * y];
        *cell = if (0..BASE.pow(3)).contains(cell) {
            *cell * BASE + id
        } else {
            -1
        };
        return;
    }
    let half = size / 2;
    for row in [y, y + half] {
        for col in [x, x + half] {
            visit(out, id, planes, col, row, half);
        }
    }
}

pub(super) fn pack(vertices: &[f32], links: &[i64], words: u32) -> Result<Vec<i64>> {
    let width = ROUGH.graph[0];
    let meshes = links.len() / width;
    if words as usize != STRIDE
        || meshes == 0
        || links.len() != meshes * width
        || vertices.len() != meshes * ROUGH.vertices * 3
    {
        return Err("incompatible certified support layout".into());
    }
    let mut packed = Vec::with_capacity(meshes * STRIDE);
    for (points, graph) in vertices
        .as_chunks::<{ ROUGH.vertices * 3 }>()
        .0
        .iter()
        .zip(links.as_chunks::<{ ROUGH.graph[0] }>().0)
    {
        packed.extend_from_slice(graph);
        Hull::new(points, graph)?.append(&mut packed);
    }
    Ok(packed)
}

#[cfg(test)]
mod tests {
    use super::*;

    // Include a near-coincident pair and two disconnected components. A
    // global winner alone cannot certify the endpoint in this graph.
    const P: [[f32; 3]; 5] = [
        [0.25, 0.5, 0.25],
        [0.25, 0.5, 0.25000003],
        [-0.25, -0.125, 0.5],
        [-0.375, 0.0, -0.75],
        [0.5, 0.0, -0.75],
    ];
    const EDGES: [&[i64]; 5] = [&[1, 2], &[2], &[0, 1], &[4], &[3]];

    fn graph() -> (Vec<f32>, Vec<i64>) {
        let mut points = P.as_flattened().to_vec();
        points.resize(3 * ROUGH.vertices, 0.0);
        let mut links = vec![0; ROUGH.vertices + 1];
        links[0] = (links.len() + 1) as i64;
        for (i, row) in EDGES.iter().enumerate() {
            links.extend_from_slice(row);
            links[i + 1] = (links.len() + 1) as i64;
        }
        links.resize(ROUGH.graph[0], 0);
        (points, links)
    }

    #[test]
    fn rejects_malformed_prefixes_neighbors_and_descriptors() {
        let (points, links) = graph();
        assert!(pack(&points, &links, (STRIDE - 1) as u32).is_err());
        assert!(pack(&points[1..], &links, STRIDE as u32).is_err());
        assert!(pack(&points, &links[1..], STRIDE as u32).is_err());
        for (i, value) in [
            (0, 1),
            (1, -1),
            (1, links[0]),
            (1, 50_000),
            (ROUGH.vertices + 1, -1),
            (ROUGH.vertices + 1, P.len() as i64),
        ] {
            let mut invalid = links.clone();
            invalid[i] = value;
            assert!(pack(&points, &invalid, STRIDE as u32).is_err());
        }
    }

    #[test]
    fn overflow_and_unsupported_coordinates_preserve_the_walk() -> Result<()> {
        let (mut points, links) = graph();
        for x in [0.0_f32, 1.00001] {
            points.fill(x);
            let packed = pack(&points, &links, STRIDE as u32)?;
            assert_eq!(packed[..links.len()], links);
            assert!(packed[links.len()..].iter().all(|&v| v == 0));
        }
        Ok(())
    }

    #[test]
    fn only_bidirectional_edges_permit_elimination() -> Result<()> {
        let (points, links) = graph();
        let hull = Hull::new(&points, &links)?;
        let candidates = 1 + BASE * (2 + BASE * (3 + BASE * 4));
        let word = hull.certificate(candidates);
        assert_eq!(word / 64, candidates);
        assert_eq!(word & 63, 0b000110); // AC and BC, no BA edge
        assert_eq!(hull.certificate(-1), 0);
        Ok(())
    }

    fn score(d: [f32; 3], p: [f32; 3]) -> f32 {
        d[2].mul_add(p[2], d[0].mul_add(p[0], d[1] * p[1]))
    }

    fn check_cell(code: i64, d: [f32; 3]) {
        let fields = code / 64;
        for (i, p) in P.iter().enumerate() {
            if EDGES[i]
                .iter()
                .all(|&j| score(d, *p) >= score(d, P[j as usize]))
            {
                assert!((0..4).any(|k| fields / BASE.pow(k) % BASE == i as i64 + 1));
            }
        }
    }

    #[test]
    fn every_certified_cell_keeps_all_stationary_vertices() -> Result<()> {
        let (points, links) = graph();
        let packed = pack(&points, &links, STRIDE as u32)?;
        let (tags, dictionary) = packed[links.len()..].split_at(CELLS / 4);
        let mut used = 0;
        for slot in 0..CELLS {
            let index = (tags[slot / 4] >> (15 * (slot % 4))) & 32767;
            let word = dictionary[index as usize];
            if word == 0 {
                continue;
            }
            let chart = slot / (SIDE * SIDE);
            let axis = chart / 2;
            let x = slot % SIDE;
            let y = slot / SIDE % SIDE;
            let mut d = [0.0_f32; 3];
            d[axis] = if chart.is_multiple_of(2) { 1.0 } else { -1.0 };
            // Both sides of the diagonal, including cell and chart boundaries.
            for corner in [0, 1] {
                d[(axis + 1) % 3] = (x + corner) as f32 / 128.0 - 1.0;
                d[(axis + 2) % 3] = (y + 1 - corner) as f32 / 128.0 - 1.0;
                check_cell(word, d);
            }
            used += 1;
        }
        assert!(used > CELLS / 2);
        Ok(())
    }
}
