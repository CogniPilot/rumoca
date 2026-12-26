// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The stage verifier and the live Newton graph share the same validated
//! vertex arrays, support graph, polygon incidence and device argument order.
use crate::Result;
use rumoca_exec_cuda::{CudaDriver, CudaKernelArgument as Arg};
use std::{fs, path::Path};
pub(crate) const GEOMETRIES: usize = 66;
const MESHES: usize = 20;
const VERTICES: usize = 143;
const DEGREE: usize = 17;
const GRAPH: usize = 1277;
const SUPPORT_SLOTS: usize = DEGREE + 1;
const SLOT_BYTES: usize = 4 * size_of::<f32>();
pub(crate) const MESH: i32 = 7;
// Convex entries of the SONIC collision table in MuJoCo Warp 4.1 launch order.
const BOX: i32 = 6;
pub(crate) const FAMILIES: [(i32, i32); 5] =
    [(2, MESH), (3, MESH), (BOX, BOX), (BOX, MESH), (MESH, MESH)];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SupportLayout {
    Indexed,
    Packed,
}

impl SupportLayout {
    pub(crate) fn from_slots(slots: usize) -> Result<Self> {
        match slots {
            0 => Ok(Self::Indexed),
            SUPPORT_SLOTS => Ok(Self::Packed),
            _ => Err("unsupported convex support layout".into()),
        }
    }

    fn mesh_bytes(self) -> usize {
        match self {
            Self::Indexed => GRAPH * size_of::<i64>(),
            Self::Packed => VERTICES * SUPPORT_SLOTS * SLOT_BYTES,
        }
    }
}

pub(crate) fn bytes(root: &Path, name: &str, count: usize) -> Result<Vec<u8>> {
    let data = fs::read(root.join(format!("{name}.bin")))?;
    if data.len() != count * 4 {
        return Err(format!("invalid shape for {name}").into());
    }
    Ok(data)
}

pub(crate) fn ints(root: &Path, name: &str, count: usize) -> Result<Vec<i32>> {
    let data = bytes(root, name, count)?;
    Ok(data
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(i32::from_le_bytes)
        .collect())
}

pub(crate) fn upload(device: &CudaDriver, data: &[u8]) -> Result<Arg> {
    let address = device.alloc_bytes(data.len())?;
    device.copy_bytes_h2d(address, data)?;
    Ok(Arg::Address(address))
}

fn validate_graph(graph: &[i32], count: usize) -> Result<()> {
    if !(10..=VERTICES).contains(&count)
        || graph.first() != Some(&(count as i32))
        || graph.len() < 2 + 2 * count
    {
        return Err("expected a bounded convex mesh with an adjacency graph".into());
    }
    let (indices, edges) = graph[2..].split_at(2 * count);
    for vertex in 0..count {
        if indices[count + vertex] as usize >= count {
            return Err("invalid mesh vertex".into());
        }
        let start = usize::try_from(indices[vertex])?;
        let neighbors = edges.get(start..).ok_or("invalid edge offset")?;
        let end = neighbors
            .iter()
            .position(|&i| i == -1)
            .ok_or("unterminated edge row")?;
        if end > DEGREE || end == 0 || neighbors[..end].iter().any(|&i| i as usize >= count) {
            return Err("unsupported convex adjacency row".into());
        }
    }
    Ok(())
}

// Copy coordinates verbatim once at upload. Only the first slot carries a
// mesh ID; neighbor slots use the graph ID used by the next hill-climb step.
fn pack_support(destination: &mut [u8], graph: &[i32], vertices: &[u8]) {
    let count = graph[0] as usize;
    let (offsets, rest) = graph[2..].split_at(count);
    let (ids, edges) = rest.split_at(count);
    let rows = destination
        .as_chunks_mut::<{ SUPPORT_SLOTS * SLOT_BYTES }>()
        .0
        .iter_mut();
    for (vertex, row) in rows.take(count).enumerate() {
        let neighbors = &edges[offsets[vertex] as usize..];
        let ordered = std::iter::once(vertex as i32).chain(neighbors.iter().copied());
        for (edge, (slot, index)) in row
            .as_chunks_mut::<SLOT_BYTES>()
            .0
            .iter_mut()
            .zip(ordered)
            .enumerate()
        {
            if index == -1 {
                slot[12..].copy_from_slice(&(-1.0_f32).to_le_bytes());
                break;
            }
            let id = ids[index as usize];
            let key = if edge == 0 { id } else { index };
            slot[..12].copy_from_slice(&vertices[id as usize * 12..][..12]);
            slot[12..].copy_from_slice(&(key as f32).to_le_bytes());
        }
    }
}

fn pack_meshes(root: &Path, layout: SupportLayout) -> Result<(Vec<u8>, Vec<u8>)> {
    let starts = ints(root, "mesh_vertadr", MESHES)?;
    let counts = ints(root, "mesh_vertnum", MESHES)?;
    let offsets = ints(root, "mesh_graphadr", MESHES)?;
    let vertices = bytes(root, "mesh_vert", 1154 * 3)?;
    let topology = ints(root, "mesh_graph", 16870)?;
    let mut points = vec![0; MESHES * VERTICES * 12];
    let stride = layout.mesh_bytes();
    let mut graphs = vec![0; MESHES * stride];
    for mesh in 0..MESHES {
        let count = usize::try_from(counts[mesh])?;
        let start = usize::try_from(starts[mesh])? * 12;
        let offset = usize::try_from(offsets[mesh])?;
        // Two header words, vertex edge offsets, mesh IDs and adjacency lists
        // for a triangulated closed convex hull. The face table follows.
        if !(10..=VERTICES).contains(&count) {
            return Err("unexpected convex hull size".into());
        }
        let graph = topology
            .get(offset..offset + 9 * count - 10)
            .ok_or("invalid mesh graph")?;
        validate_graph(graph, count)?;
        let data = vertices
            .get(start..start + count * 12)
            .ok_or("invalid mesh vertices")?;
        points[mesh * VERTICES * 12..][..data.len()].copy_from_slice(data);
        let destination = &mut graphs[mesh * stride..][..stride];
        if layout == SupportLayout::Packed {
            pack_support(destination, graph, data);
        } else {
            for (word, &value) in destination.as_chunks_mut::<8>().0.iter_mut().zip(graph) {
                word.copy_from_slice(&i64::from(value).to_le_bytes());
            }
        }
    }
    Ok((points, graphs))
}

const FACES: usize = 278;
const FACE_ROWS: usize = 2052;
const VERTEX_ROWS: usize = 1154;
struct MeshRows {
    starts: Vec<i32>,
    counts: Vec<i32>,
}

impl MeshRows {
    fn read(root: &Path, prefix: &str, rows: usize) -> Result<Self> {
        Ok(Self {
            starts: ints(root, &format!("mesh_{prefix}adr"), rows)?,
            counts: ints(root, &format!("mesh_{prefix}num"), rows)?,
        })
    }

    fn range(&self, index: usize, limit: usize) -> Result<std::ops::Range<usize>> {
        let start = usize::try_from(self.starts[index])?;
        let count = usize::try_from(self.counts[index])?;
        if start + count > limit {
            return Err(format!("invalid mesh metadata row {index}").into());
        }
        Ok(start..start + count)
    }
}

fn adjacency<const ROWS: usize, const WIDTH: usize>(
    root: &Path,
    name: &str,
    groups: &MeshRows,
    sizes: &MeshRows,
    rows: usize,
) -> Result<Vec<u8>> {
    let offsets = MeshRows::read(root, name, rows)?;
    let values = ints(root, &format!("mesh_{name}"), 6328)?;
    let mut storage = vec![0; MESHES * ROWS * WIDTH * 8];
    for (mesh, &count) in sizes.counts[..MESHES].iter().enumerate() {
        let group = groups.range(mesh, rows)?;
        if group.is_empty() || group.len() > ROWS {
            return Err(format!("unsupported {name} shape").into());
        }
        for (row, index) in group.enumerate() {
            let ids = &values[offsets.range(index, values.len())?];
            if ids.len() >= WIDTH || ids.iter().any(|&id| id < 0 || id >= count) {
                return Err(format!("invalid {name} neighborhood").into());
            }
            let offset = (mesh * ROWS + row) * WIDTH * 8;
            let data = std::iter::once(ids.len() as i32).chain(ids.iter().copied());
            for (word, value) in storage[offset..]
                .as_chunks_mut::<8>()
                .0
                .iter_mut()
                .zip(data)
            {
                word.copy_from_slice(&i64::from(value).to_le_bytes());
            }
        }
    }
    Ok(storage)
}

pub(crate) fn mesh_inputs(
    device: &CudaDriver,
    root: &Path,
    layout: SupportLayout,
) -> Result<[Arg; 7]> {
    let kinds = ints(root, "geom_type", GEOMETRIES)?;
    let meshes = ints(root, "geom_dataid", GEOMETRIES)?;
    if kinds
        .iter()
        .zip(&meshes)
        .any(|(&kind, &mesh)| kind == MESH && mesh as usize >= MESHES)
    {
        return Err("invalid mesh ID".into());
    }
    let (points, graphs) = pack_meshes(root, layout)?;
    let polygons = MeshRows::read(root, "poly", MESHES)?;
    let vertices = MeshRows::read(root, "vert", MESHES)?;
    let incidence = adjacency::<VERTICES, 13>(root, "polymap", &vertices, &polygons, VERTEX_ROWS)?;
    let faces = adjacency::<FACES, 20>(root, "polyvert", &polygons, &vertices, FACE_ROWS)?;
    let raw = bytes(root, "mesh_polynormal", FACE_ROWS * 3)?;
    let mut normals = vec![0; MESHES * FACES * 12];
    for mesh in 0..MESHES {
        let range = polygons.range(mesh, FACE_ROWS)?;
        let data = &raw[range.start * 12..range.end * 12];
        normals[mesh * FACES * 12..][..data.len()].copy_from_slice(data);
    }
    Ok([
        upload(device, &bytes(root, "geom_dataid", GEOMETRIES)?)?,
        upload(device, &points)?,
        upload(device, &graphs)?,
        upload(device, &bytes(root, "ccd_tolerance", 1)?)?,
        upload(device, &normals)?,
        upload(device, &incidence)?,
        upload(device, &faces)?,
    ])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn support_layout_rejects_unknown_strides() -> Result<()> {
        assert_eq!(SupportLayout::from_slots(0)?, SupportLayout::Indexed);
        assert_eq!(
            SupportLayout::from_slots(SUPPORT_SLOTS)?,
            SupportLayout::Packed
        );
        assert!(SupportLayout::from_slots(DEGREE).is_err());
        Ok(())
    }

    #[test]
    fn support_rows_preserve_coordinates_and_order_but_distinguish_graph_ids() -> Result<()> {
        // Descending mesh IDs and a deliberately unsorted neighbor list.
        let mut graph = vec![10, 0];
        graph.extend([0; 10]);
        graph.extend((0..10).rev());
        graph.extend([6, 2, 8, -1]);
        validate_graph(&graph, 10)?;
        let vertices = (0..30)
            .flat_map(|i| (i as f32).to_le_bytes())
            .collect::<Vec<_>>();
        let mut packed = vec![0; SupportLayout::Packed.mesh_bytes()];
        pack_support(&mut packed, &graph, &vertices);
        let words = packed.as_chunks::<4>().0;
        let row = &words[6 * SUPPORT_SLOTS * 4..];
        for (slot, expected) in [
            [9.0_f32, 10.0, 11.0, 3.0],
            [9.0, 10.0, 11.0, 6.0],
            [21.0, 22.0, 23.0, 2.0],
            [3.0, 4.0, 5.0, 8.0],
        ]
        .iter()
        .enumerate()
        {
            assert_eq!(row[slot * 4..][..4], expected.map(f32::to_le_bytes));
        }
        assert_eq!(row[19], (-1.0_f32).to_le_bytes());
        Ok(())
    }
}
