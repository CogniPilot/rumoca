// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Conservative support certificates for a fixed binary32 mesh. See
//! examples/benchmarks/microduck_training/support.md for the rounding proof.

use super::{ROUGH, Result};
use std::collections::{BTreeMap, BTreeSet};

const SIDE: usize = 256;
const CELLS: usize = 6 * SIDE * SIDE;
const DICTIONARY: usize = 24_576;
const STRIDE: usize = ROUGH.graph[0] + CELLS / 4 + DICTIONARY;
const CODES: usize = 1 << 15;
const LEAVES: usize = 23_552;
const OFFSET: usize = 6_144;
const MID_TAGS: usize = (CODES - DICTIONARY) * 4;
const DEEP_TAGS: usize = (CODES - LEAVES) * 4;
const REFINED: usize = ROUGH.graph[0] + CELLS / 4 + CODES + MID_TAGS + DEEP_TAGS;

// A module cannot select a different ABI by giving a supported length to
// the wrong symbol. Legacy CSR-only modules have a separate frame symbol.
pub(super) fn layout(v1: Option<u32>, v11: Option<u32>) -> Result<Option<u32>> {
    match (v1, v11) {
        (None, None) => Ok(None),
        (Some(n), None) if n as usize == STRIDE => Ok(Some(n)),
        (None, Some(n)) if n as usize == REFINED => Ok(Some(n)),
        _ => Err("missing or inconsistent support table version or size".into()),
    }
}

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

    fn cells<const SCALE: usize>(&self, map: &[usize], tiles: usize) -> Vec<i64> {
        let mut out = vec![0; tiles * SCALE * SCALE];
        if tiles == 0 {
            return out;
        }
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
            for chart in 0..6 {
                let planes: Vec<_> = edges.iter().map(|e| e.on_chart(chart)).collect();
                Raster::<SCALE> {
                    cells: &mut out,
                    map,
                    chart,
                }
                .visit(id as i64 + 1, &planes, 0, 0, SIDE * SCALE);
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

    fn append_v1(&self, out: &mut Vec<i64>) {
        let mut dict = Dictionary::new();
        let mut tags = vec![0; CELLS / 4];
        for (slot, raw) in self.cells::<1>(&[], CELLS).into_iter().enumerate() {
            tag(
                &mut tags,
                slot,
                dict.intern(self.certificate(raw), DICTIONARY),
            );
        }
        out.extend(tags);
        dict.words.resize(DICTIONARY, 0);
        out.extend(dict.words);
    }

    fn append_refined(&self, out: &mut Vec<i64>) {
        let mut roots = self.cells::<1>(&[], CELLS);
        let mut map = vec![usize::MAX; CELLS];
        let mut patches = 0;
        for (slot, raw) in roots.iter_mut().enumerate() {
            let word = self.certificate(*raw);
            if *raw != 0 && !complete(word) && patches < CODES - DICTIONARY {
                map[slot] = patches;
                patches += 1;
            }
            *raw = word;
        }
        let mut middle = self.cells::<4>(&map, patches);
        for raw in &mut middle {
            *raw = self.certificate(*raw);
        }
        let mut dict = Dictionary::shared(&roots, &middle, &map);
        let mut tags = vec![0; CELLS / 4];
        for (slot, word) in roots.into_iter().enumerate() {
            let code = if map[slot] == usize::MAX {
                dict.intern(word, DICTIONARY)
            } else {
                DICTIONARY + map[slot]
            };
            tag(&mut tags, slot, code);
        }
        let mut mid = vec![0; MID_TAGS];
        let mut leaves = Vec::new();
        for (slot, word) in middle.into_iter().enumerate() {
            let code = if !complete(word) && leaves.len() < CODES - LEAVES {
                leaves.push(slot);
                LEAVES + leaves.len() - 1
            } else {
                dict.intern(word, OFFSET + LEAVES).saturating_sub(OFFSET)
            };
            tag(&mut mid, slot, code);
        }
        let fine = self.leaf_tags(&map, patches, &leaves, &mut dict);
        dict.words.resize(CODES, 0);
        out.extend(tags);
        out.extend(dict.words);
        out.extend(mid);
        out.extend(fine);
    }

    fn leaf_tags(
        &self,
        map: &[usize],
        patches: usize,
        leaves: &[usize],
        dict: &mut Dictionary,
    ) -> Vec<i64> {
        let mut tags = vec![0; DEEP_TAGS];
        if leaves.is_empty() {
            return tags;
        }
        let fine = self.cells::<16>(map, patches);
        for (k, &cell) in leaves.iter().enumerate() {
            // The two refinements each cover a 4 x 4 square. Map a leaf
            // back into its parent patch's row-major 16 x 16 grid.
            let base = (cell / 16) * 256 + ((cell / 4) % 4) * 64 + (cell % 4) * 4;
            for j in 0..16 {
                let raw = fine[base + (j / 4) * 16 + j % 4];
                tag(
                    &mut tags,
                    16 * k + j,
                    dict.intern(self.certificate(raw), CODES),
                );
            }
        }
        tags
    }
}

// This is a layout choice only. Refinement improves the chance of a
// conclusive score comparison. It never changes what counts as a proof.
fn complete(word: i64) -> bool {
    let ids = word >> 6;
    let edges = if ids < BASE {
        0
    } else if ids < BASE.pow(2) {
        1
    } else if ids < BASE.pow(3) {
        7
    } else {
        63
    };
    ids != 0 && word & 63 == edges
}

fn tag(tags: &mut [i64], slot: usize, code: usize) {
    tags[slot / 4] |= (code as i64) << (15 * (slot % 4));
}

struct Dictionary {
    codes: BTreeMap<i64, usize>,
    words: Vec<i64>,
}

impl Dictionary {
    fn new() -> Self {
        Self {
            codes: BTreeMap::from([(0, 0)]),
            words: vec![0],
        }
    }

    // The middle window is shifted by OFFSET. Reserve its zero for the
    // ordered fallback and use the preceding slots for coarse-only entries.
    fn shared(roots: &[i64], middle: &[i64], map: &[usize]) -> Self {
        let used: BTreeSet<_> = middle.iter().copied().filter(|&w| complete(w)).collect();
        let mut dict = Self::new();
        for (word, &patch) in roots.iter().zip(map) {
            if patch == usize::MAX && !used.contains(word) {
                dict.intern(*word, OFFSET);
            }
            if dict.words.len() == OFFSET {
                break;
            }
        }
        dict.words.resize(OFFSET + 1, 0);
        dict
    }

    fn intern(&mut self, word: i64, limit: usize) -> usize {
        let next = self.words.len();
        match self.codes.get(&word) {
            Some(&code) if code < limit => code,
            None if next < limit => {
                self.codes.insert(word, next);
                self.words.push(word);
                next
            }
            _ => 0, // Missing capacity always selects the original walk.
        }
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

struct Raster<'a, const SCALE: usize> {
    cells: &'a mut [i64],
    map: &'a [usize],
    chart: usize,
}

impl<const SCALE: usize> Raster<'_, SCALE> {
    fn tile(&self, x: usize, y: usize) -> usize {
        let cell = self.chart * SIDE * SIDE + (y / SCALE) * SIDE + x / SCALE;
        if SCALE == 1 { cell } else { self.map[cell] }
    }

    // Discard a square only if one neighbor strictly dominates throughout
    // its padded area. Descend below a coarse cell only for requested tiles.
    fn visit(&mut self, id: i64, planes: &[Plane], x: usize, y: usize, size: usize) {
        let side = (SIDE * SCALE) as f64;
        let cx = (2 * x + size) as f64 / side - 1.0;
        let cy = (2 * y + size) as f64 / side - 1.0;
        let r = size as f64 / side;
        if planes
            .iter()
            .any(|p| cx * p.x + cy * p.y + p.offset > r * p.norm)
        {
            return;
        }
        if size == SCALE && self.tile(x, y) == usize::MAX {
            return;
        }
        if size == 1 {
            let slot = self.tile(x, y) * SCALE * SCALE + (y % SCALE) * SCALE + x % SCALE;
            let cell = &mut self.cells[slot];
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
                self.visit(id, planes, col, row, half);
            }
        }
    }
}

pub(super) fn pack(vertices: &[f32], links: &[i64], words: u32) -> Result<Vec<i64>> {
    let width = ROUGH.graph[0];
    let meshes = links.len() / width;
    if !matches!(words as usize, STRIDE | REFINED)
        || meshes == 0
        || links.len() != meshes * width
        || vertices.len() != meshes * ROUGH.vertices * 3
    {
        return Err("incompatible certified support layout".into());
    }
    let mut packed = Vec::with_capacity(meshes * words as usize);
    for (points, graph) in vertices
        .as_chunks::<{ ROUGH.vertices * 3 }>()
        .0
        .iter()
        .zip(links.as_chunks::<{ ROUGH.graph[0] }>().0)
    {
        packed.extend_from_slice(graph);
        let hull = Hull::new(points, graph)?;
        if words as usize == REFINED {
            hull.append_refined(&mut packed);
        } else {
            hull.append_v1(&mut packed);
        }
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
            let refined = pack(&points, &links, REFINED as u32)?;
            assert_eq!(refined[..links.len()], links);
            // Even overflowed roots may allocate child tags. Every reachable
            // dictionary word must still be the ordered fallback.
            assert!(refined[133_496..166_264].iter().all(|&v| v == 0));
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

    #[test]
    fn widths_must_match_one_descriptor() -> Result<()> {
        let old = Some(STRIDE as u32);
        let new = Some(REFINED as u32);
        assert_eq!((STRIDE, REFINED), (158_072, 235_896));
        assert_eq!(layout(None, None)?, None);
        assert_eq!(layout(old, None)?, old);
        assert_eq!(layout(None, new)?, new);
        for (v1, v11) in [(old, new), (new, None), (None, old), (None, Some(0))] {
            assert!(layout(v1, v11).is_err());
        }
        Ok(())
    }

    // Read the published V11 layout independently of the host packing
    // arithmetic, using the same zero-based slot as PollenConvex.support.
    fn read_cell(packed: &[i64], slot: usize) -> (i64, usize) {
        let read = |i: usize, x: usize| ((packed[i] >> (15 * (x % 4))) & 32767) as usize;
        let row = slot / 4096;
        let coarse = 256 * (row / 16) + (slot % 4096) / 16;
        let root = read(35192 + coarse / 4, coarse);
        if root < 24576 {
            return (packed[133496 + root], 0);
        }
        let mid = read(166264 + 4 * (root - 24576) + (row / 4) % 4, slot / 4);
        if mid < 23552 {
            return (packed[133496 + 6144 + mid], 1);
        }
        let end = read(199032 + 4 * (mid - 23552) + row % 4, slot);
        (packed[133496 + end], 2)
    }

    #[test]
    fn refined_lookups_keep_every_stationary_vertex() -> Result<()> {
        let (points, links) = graph();
        let packed = pack(&points, &links, REFINED as u32)?;
        assert_eq!(packed.len(), REFINED);
        assert_eq!(packed[..links.len()], links);
        let mut seen = [0; 3];
        for cell in 0..CELLS {
            let chart = cell / (SIDE * SIDE);
            let axis = chart / 2;
            let mut d = [0.0_f32; 3];
            d[axis] = if chart.is_multiple_of(2) { 1.0 } else { -1.0 };
            for corner in [0, 1] {
                let x = 16 * (cell % SIDE) + 15 * corner;
                let y = 16 * (cell / SIDE % SIDE) + 15 * (1 - corner);
                let (word, depth) = read_cell(&packed, 4096 * (4096 * chart + y) + x);
                if word != 0 {
                    d[(axis + 1) % 3] = (x + corner) as f32 / 2048.0 - 1.0;
                    d[(axis + 2) % 3] = (y + 1 - corner) as f32 / 2048.0 - 1.0;
                    check_cell(word, d);
                    seen[depth] += 1;
                }
            }
        }
        assert!(seen[0] > 0 && seen[2] > 0);
        Ok(())
    }

    #[test]
    fn adaptive_levels_agree_on_both_sides_of_a_tie() -> Result<()> {
        // Along the +X chart, the stationary vertex of this three-point
        // chain switches when d.y crosses zero (x = 2048). Cells touching
        // the tie have three candidates without a mutual endpoint edge.
        let mut points = vec![0.0; 3 * ROUGH.vertices];
        points[1] = -0.5;
        points[7] = 0.5;
        let mut links = vec![0; ROUGH.graph[0]];
        let start = ROUGH.vertices + 2;
        links[..4].copy_from_slice(&[0, 1, 3, 4].map(|i| (start + i) as i64));
        links[start - 1..start + 3].copy_from_slice(&[1, 0, 2, 1]);
        let packed = pack(&points, &links, REFINED as u32)?;
        for (delta, depth) in [(1, 2), (4, 1), (16, 0)] {
            assert_eq!(read_cell(&packed, 2048 + delta), (3 * 64, depth));
            assert_eq!(read_cell(&packed, 2047 - delta), (64, depth));
        }
        for x in [2047, 2048] {
            let (word, depth) = read_cell(&packed, x);
            assert_eq!(depth, 2);
            assert_eq!(word / 64, 3 + BASE * (2 + BASE));
        }
        Ok(())
    }
}
