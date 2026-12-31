// SPDX-License-Identifier: Apache-2.0
// Mesh graph and polygon incidence layout from MuJoCo Warp 3.8.1, collision_gjk.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

use super::Result;
use std::collections::BTreeMap;

/// Shapes of the checked Modelica mesh operations. A single graph column
/// stores CSR, otherwise every row stores the same number of neighbors.
#[derive(Clone, Copy)]
pub(super) struct Layout {
    pub(super) graph: [usize; 2],
    pub(super) vertices: usize,
    pub(super) faces: usize,
    pub(super) incident: usize,
    pub(super) corners: usize,
}

#[derive(Default)]
pub(crate) struct Hulls {
    pub(crate) vertices: Vec<f32>,
    pub(crate) graph: Vec<i64>,
    pub(crate) normals: Vec<f32>,
    pub(crate) incidence: Vec<i64>,
    pub(crate) polygons: Vec<i64>,
}

pub(super) struct Source {
    pub(super) graph: Vec<i32>,
    pub(super) graph_start: Vec<i32>,
    pub(super) vertices: Vec<f32>,
    pub(super) vertex_start: Vec<i32>,
    pub(super) face_start: Vec<i32>,
    pub(super) normals: Vec<f32>,
    pub(super) incident: Vec<i32>,
    pub(super) incident_start: Vec<i32>,
    pub(super) incident_count: Vec<i32>,
    pub(super) polygon: Vec<i32>,
    pub(super) polygon_start: Vec<i32>,
    pub(super) polygon_count: Vec<i32>,
}

fn ragged(data: &[i32], start: i32, count: i32) -> Result<&[i32]> {
    if count == 0 {
        // A hull vertex omitted by polygon simplification can have no incident faces.
        return Ok(&[]);
    }
    let first = usize::try_from(start)?;
    data.get(first..first + usize::try_from(count)?)
        .ok_or_else(|| "invalid mesh incidence offset".into())
}

fn span(starts: &[i32], index: usize, limit: usize) -> Result<std::ops::Range<usize>> {
    let begin = usize::try_from(*starts.get(index).ok_or("invalid mesh id")?)?;
    let end = starts[index + 1..]
        .iter()
        .find(|i| **i >= 0)
        .copied()
        .map(usize::try_from)
        .transpose()?
        .unwrap_or(limit);
    if begin >= end || end > limit {
        return Err("invalid or empty convex mesh range".into());
    }
    Ok(begin..end)
}

impl Source {
    fn check_face(&self, faces: &std::ops::Range<usize>, face: usize, raw: i32) -> Result<()> {
        if !faces.contains(&face) || !self.polygon(face)?.contains(&raw) {
            return Err("bad vertex-to-polygon incidence".into());
        }
        Ok(())
    }

    fn check_vertex(&self, vertex: usize, face: usize) -> Result<()> {
        if !self.incident(vertex)?.contains(&i32::try_from(face)?) {
            return Err("bad polygon-to-vertex incidence".into());
        }
        Ok(())
    }

    fn incident(&self, index: usize) -> Result<&[i32]> {
        ragged(
            &self.incident,
            self.incident_start[index],
            self.incident_count[index],
        )
    }

    fn polygon(&self, index: usize) -> Result<&[i32]> {
        ragged(
            &self.polygon,
            self.polygon_start[index],
            self.polygon_count[index],
        )
    }
}

fn neighbors(edges: &[i32], offset: i32, count: usize) -> Result<&[i32]> {
    let row = edges
        .get(usize::try_from(offset)?..)
        .ok_or("invalid adjacency offset")?;
    let degree = row
        .iter()
        .position(|&id| id < 0)
        .ok_or("missing adjacency terminator")?;
    if degree == 0 || row[..degree].iter().any(|&id| id as usize >= count) {
        return Err("empty adjacency or invalid graph-local id".into());
    }
    Ok(&row[..degree])
}

impl Layout {
    fn append_graph(&self, dst: &mut Vec<i64>, edges: &[i32], starts: &[i32]) -> Result<()> {
        let [rows, cols] = self.graph;
        let base = dst.len();
        if cols == 1 {
            // One-based offsets index the Modelica array. Values remain
            // zero-based because Warp's support cache contains local IDs.
            if rows <= self.vertices || starts.len() > self.vertices {
                return Err("invalid CSR vertex bound".into());
            }
            dst.resize(base + self.vertices + 1, 0);
            dst[base] = i64::try_from(self.vertices + 2)?;
        } else if starts.len() != rows {
            return Err("unexpected dense support graph length".into());
        }
        for (i, &offset) in starts.iter().enumerate() {
            let ids = neighbors(edges, offset, starts.len())?;
            dst.extend(ids.iter().map(|&x| i64::from(x)));
            if cols == 1 && dst.len() - base > rows {
                return Err("convex CSR graph overflow".into());
            }
            if cols == 1 {
                dst[base + i + 1] = i64::try_from(dst.len() - base + 1)?;
            } else {
                let pad = cols
                    .checked_sub(ids.len())
                    .ok_or("unsupported convex graph degree")?;
                dst.resize(dst.len() + pad, -1);
            }
        }
        dst.resize(base + rows * cols, 0);
        Ok(())
    }
}

// Graph-local IDs already index the ordered support walk. Remap both incidence
// tables with the same bijection, preserving IDs for equality and traversal.
fn local_ids(vertices: &[i32], count: usize) -> Result<BTreeMap<i32, i64>> {
    let mut ids = BTreeMap::new();
    for (index, &raw) in vertices.iter().enumerate() {
        if usize::try_from(raw)? >= count || ids.insert(raw, i64::try_from(index)?).is_some() {
            return Err("invalid or duplicate graph vertex".into());
        }
    }
    Ok(ids)
}

impl Hulls {
    pub(super) fn append(&mut self, source: &Source, mesh: usize, layout: Layout) -> Result<()> {
        let graph = &source.graph[span(&source.graph_start, mesh, source.graph.len())?];
        let vertices = span(&source.vertex_start, mesh, source.vertices.len() / 3)?;
        let faces = span(&source.face_start, mesh, source.normals.len() / 3)?;
        let count = usize::try_from(*graph.first().ok_or("missing support graph")?)?;
        if count == 0
            || count > layout.vertices
            || graph.len() < 2 + 2 * count
            || faces.len() > layout.faces
        {
            return Err("unsupported convex mesh size".into());
        }
        let ids = &graph[2 + count..2 + 2 * count];
        let compact = local_ids(ids, vertices.len())?;
        layout.append_graph(
            &mut self.graph,
            &graph[2 + 2 * count..],
            &graph[2..2 + count],
        )?;
        for &raw in ids {
            let vertex = vertices.start + usize::try_from(raw)?;
            self.vertices
                .extend_from_slice(&source.vertices[3 * vertex..3 * vertex + 3]);
            let adjacent = source.incident(vertex)?;
            if adjacent.len() > layout.incident {
                return Err("too many incident mesh faces".into());
            }
            self.incidence.push(adjacent.len() as i64);
            for &index in adjacent {
                let face = faces.start + usize::try_from(index)?;
                source.check_face(&faces, face, raw)?;
                self.incidence.push(i64::from(index));
            }
            self.incidence
                .resize(self.incidence.len() + layout.incident - adjacent.len(), 0);
        }
        self.vertices
            .resize(self.vertices.len() + 3 * (layout.vertices - count), 0.);
        self.incidence.resize(
            self.incidence.len() + (layout.incident + 1) * (layout.vertices - count),
            0,
        );
        for face in faces.clone() {
            self.normals
                .extend_from_slice(&source.normals[3 * face..3 * face + 3]);
            let polygon = source.polygon(face)?;
            if !(3..=layout.corners).contains(&polygon.len()) {
                return Err("unsupported convex polygon".into());
            }
            self.polygons.push(polygon.len() as i64);
            for raw in polygon {
                let id = *compact
                    .get(raw)
                    .ok_or("polygon vertex absent from support hull")?;
                source.check_vertex(vertices.start + usize::try_from(*raw)?, face - faces.start)?;
                self.polygons.push(id);
            }
            self.polygons
                .resize(self.polygons.len() + layout.corners - polygon.len(), 0);
        }
        self.normals
            .resize(self.normals.len() + 3 * (layout.faces - faces.len()), 0.);
        self.polygons.resize(
            self.polygons.len() + (layout.corners + 1) * (layout.faces - faces.len()),
            0,
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn original_index_mapping_is_injective_and_ordered() -> Result<()> {
        let compact = local_ids(&[257, 45, 301, 1], 302)?;
        let face = [301, 45, 257].map(|i| compact[&i]);
        assert_eq!(face, [2, 1, 0]);
        assert!(local_ids(&[99, 98, 99], 100).is_err());
        assert!(local_ids(&[2, 100], 100).is_err());
        Ok(())
    }

    #[test]
    fn ordered_hill_climb_preserves_full_degree_and_rejects_truncation() -> Result<()> {
        let row = [7, 5, 12, 3, 4, 1, 8, 10, 11, 9, 2, 6, 0, -1];
        assert_eq!(neighbors(&row, 0, 64)?, &row[..13]);
        assert!(neighbors(&row[..13], 0, 64).is_err());
        assert!(neighbors(&[64, -1], 0, 64).is_err());
        assert_eq!(ragged(&[], -1, 0)?, &[] as &[i32]);
        Ok(())
    }

    #[test]
    fn dense_and_compressed_tables_keep_tie_order_and_local_offsets() -> Result<()> {
        let mut layout = Layout {
            graph: [3, 3],
            vertices: 4,
            faces: 1,
            incident: 1,
            corners: 3,
        };
        let starts = [0, 3, 5];
        let edges = [2, 1, -1, 0, -1, 1, 0, -1];
        let mut out = vec![79];
        layout.append_graph(&mut out, &edges, &starts)?;
        assert_eq!(out, [79, 2, 1, -1, 0, -1, -1, 1, 0, -1]);
        layout.graph = [11, 1];
        layout.append_graph(&mut out, &edges, &starts)?;
        assert_eq!(&out[10..], &[6, 8, 9, 11, 0, 2, 1, 0, 1, 0, 0]);
        for invalid in [[9, 1], [4, 2], [3, 2]] {
            layout.graph = invalid;
            assert!(
                layout
                    .append_graph(&mut out, &[2, 1, 0, -1], &[0; 3])
                    .is_err()
            );
        }
        Ok(())
    }
}
