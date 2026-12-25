// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Pack the two static sole hulls without changing the adjacency or face order.

use crate::{GEOMS, Result, Trace};

const VERTICES: usize = 64;
const INCIDENT: usize = 9;
const MESHES: usize = 39;

#[derive(Default)]
pub(crate) struct Hulls {
    pub vertex: Vec<f32>,
    pub neighbor: Vec<i64>,
    pub face_count: Vec<i64>,
    pub normal: Vec<f32>,
    pub corner_count: Vec<i64>,
    pub corners: Vec<f32>,
}

struct Mesh {
    graph: Vec<i32>,
    vertex: Vec<f32>,
    map_start: Vec<i32>,
    map_count: Vec<i32>,
    incident: Vec<i32>,
    normal: Vec<f32>,
    face_start: Vec<i32>,
    face_count: Vec<i32>,
    polygon: Vec<i32>,
}

impl Mesh {
    fn read(trace: &Trace) -> Result<Self> {
        let vertex = trace.floats("mesh_vert")?;
        let normal = trace.floats("mesh_polynormal")?;
        let vertices = vertex.len() / 3;
        let faces = normal.len() / 3;
        Ok(Self {
            graph: trace.indices("mesh_graph")?,
            vertex,
            map_start: trace.ints("mesh_polymapadr", vertices)?,
            map_count: trace.ints("mesh_polymapnum", vertices)?,
            incident: trace.indices("mesh_polymap")?,
            normal,
            face_start: trace.ints("mesh_polyvertadr", faces)?,
            face_count: trace.ints("mesh_polyvertnum", faces)?,
            polygon: trace.indices("mesh_polyvert")?,
        })
    }

    fn incident_faces(&self, vertex: usize) -> Result<&[i32]> {
        let start = usize::try_from(*self.map_start.get(vertex).ok_or("missing vertex")?)?;
        let count = usize::try_from(self.map_count[vertex])?;
        if !(1..=INCIDENT).contains(&count) {
            return Err("unsupported incident face count".into());
        }
        self.incident
            .get(start..start + count)
            .ok_or_else(|| "bad incident offset".into())
    }

    fn corners(&self, face: usize) -> Result<&[i32]> {
        let start = usize::try_from(*self.face_start.get(face).ok_or("missing face")?)?;
        let count = usize::try_from(self.face_count[face])?;
        if !(3..=4).contains(&count) {
            return Err("sole hull requires triangle or quadrilateral faces".into());
        }
        self.polygon
            .get(start..start + count)
            .ok_or_else(|| "bad face offset".into())
    }
}

impl Hulls {
    pub(crate) fn load(trace: &Trace, soles: [i32; 2]) -> Result<Self> {
        let data = trace.ints("geom_dataid", GEOMS)?;
        let graph_start = trace.ints("mesh_graphadr", MESHES)?;
        let vertex_start = trace.ints("mesh_vertadr", MESHES)?;
        let polygon_start = trace.ints("mesh_polyadr", MESHES)?;
        let mesh = Mesh::read(trace)?;
        let mut hulls = Self::default();
        for sole in soles {
            let id = usize::try_from(data[sole as usize])?;
            let start = *graph_start.get(id).ok_or("missing sole mesh")?;
            hulls.append(
                &mesh,
                usize::try_from(start)?,
                usize::try_from(vertex_start[id])?,
                usize::try_from(polygon_start[id])?,
            )?;
        }
        Ok(hulls)
    }

    fn append(&mut self, mesh: &Mesh, start: usize, vertices: usize, faces: usize) -> Result<()> {
        let graph = mesh.graph.get(start..).ok_or("invalid graph offset")?;
        if graph.len() < 2 + 2 * VERTICES || graph[0] != VERTICES as i32 {
            return Err("expected 64-vertex MicroDuck hull".into());
        }
        let edges = &graph[2 + 2 * VERTICES..];
        for root in 0..VERTICES {
            let id = graph[2 + VERTICES + root];
            let vertex = vertices + usize::try_from(id)?;
            let point = mesh
                .vertex
                .get(3 * vertex..3 * vertex + 3)
                .ok_or("invalid hull vertex")?;
            self.vertex.extend_from_slice(point);
            self.append_edges(edges, usize::try_from(graph[2 + root])?)?;
            let polys = mesh.incident_faces(vertex)?;
            self.face_count.push(polys.len() as i64);
            for &face in polys {
                self.append_face(mesh, id, vertices, faces + usize::try_from(face)?)?;
            }
            let length = self.face_count.len() * INCIDENT;
            self.normal.resize(3 * length, 0.);
            self.corner_count.resize(length, 0);
            self.corners.resize(12 * length, 0.);
        }
        Ok(())
    }

    fn append_edges(&mut self, edges: &[i32], start: usize) -> Result<()> {
        let mut adjacent = [0_i64; INCIDENT];
        for index in 0..=INCIDENT {
            let next = *edges
                .get(start + index)
                .ok_or("unterminated neighbor list")?;
            if next == -1 && index > 0 {
                self.neighbor.extend(adjacent);
                return Ok(());
            }
            if !(0..VERTICES as i32).contains(&next) {
                return Err("invalid neighbor".into());
            }
            *adjacent.get_mut(index).ok_or("too many neighbors")? = i64::from(next) + 1;
        }
        Err("unterminated neighbor list".into())
    }

    fn append_face(&mut self, mesh: &Mesh, root: i32, base: usize, face: usize) -> Result<()> {
        let polygon = mesh.corners(face)?;
        let first = polygon
            .iter()
            .position(|&id| id == root)
            .ok_or("missing incident vertex")?;
        self.normal
            .extend_from_slice(&mesh.normal[3 * face..3 * face + 3]);
        self.corner_count.push(polygon.len() as i64);
        // Warp's hull4 for three/four corners is a cyclic permutation around the support vertex.
        for &corner in polygon[first..].iter().chain(&polygon[..first]) {
            let start = 3 * (base + usize::try_from(corner)?);
            self.corners
                .extend_from_slice(mesh.vertex.get(start..start + 3).ok_or("bad face corner")?);
        }
        self.corners.resize(self.corner_count.len() * 12, 0.);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn neighbor_order_and_index_conversion_preserve_hill_climb_tie_breaks() {
        let mut hulls = Hulls::default();
        hulls.append_edges(&[4, 63, 0, 7, -1, 8], 1).unwrap();
        assert_eq!(hulls.neighbor, [64, 1, 8, 0, 0, 0, 0, 0, 0]);
        assert!(hulls.append_edges(&[0, 1], 0).is_err());
        assert!(hulls.append_edges(&[64, -1], 0).is_err());
        assert!(hulls.append_edges(&[-1], 0).is_err());
        assert!(hulls.append_edges(&[1; INCIDENT + 1], 0).is_err());
    }
}
