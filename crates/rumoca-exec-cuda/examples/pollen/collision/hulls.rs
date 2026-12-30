// SPDX-License-Identifier: Apache-2.0
// Mesh graph and polygon incidence layout from MuJoCo Warp 3.8.1, collision_gjk.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

use crate::{GEOMS, Result, Trace};

pub(super) use crate::packed::Hulls;
use crate::packed::{Layout, Source};

const FLAT: Layout = Layout {
    graph: [64, 13],
    vertices: 143,
    faces: 278,
    incident: 12,
    corners: 19,
};

impl Source {
    fn load(trace: &Trace) -> Result<Self> {
        let graph_start = trace.indices("mesh_graphadr")?;
        let vertex_start = trace.ints("mesh_vertadr", graph_start.len())?;
        let face_start = trace.ints("mesh_polyadr", graph_start.len())?;
        let vertices = trace.floats("mesh_vert")?;
        let normals = trace.floats("mesh_polynormal")?;
        if !vertices.len().is_multiple_of(3) || !normals.len().is_multiple_of(3) {
            return Err("invalid mesh vector storage".into());
        }
        let nvert = vertices.len() / 3;
        let nface = normals.len() / 3;
        Ok(Self {
            graph: trace.indices("mesh_graph")?,
            graph_start,
            vertices,
            vertex_start,
            face_start,
            normals,
            incident: trace.indices("mesh_polymap")?,
            incident_start: trace.ints("mesh_polymapadr", nvert)?,
            incident_count: trace.ints("mesh_polymapnum", nvert)?,
            polygon: trace.indices("mesh_polyvert")?,
            polygon_start: trace.ints("mesh_polyvertadr", nface)?,
            polygon_count: trace.ints("mesh_polyvertnum", nface)?,
        })
    }
}

impl Hulls {
    pub(super) fn load(trace: &Trace, ids: &[i32]) -> Result<Self> {
        let source = Source::load(trace)?;
        let data = trace.ints("geom_dataid", GEOMS)?;
        let mut hulls = Self::default();
        for &id in ids {
            let mesh = *data
                .get(usize::try_from(id)?)
                .ok_or("invalid geometry id")?;
            hulls.append(&source, usize::try_from(mesh)?, FLAT)?;
        }
        Ok(hulls)
    }
}
