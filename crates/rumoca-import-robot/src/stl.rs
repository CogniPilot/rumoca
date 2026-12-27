// SPDX-License-Identifier: Apache-2.0
use anyhow::{Context, Result, ensure};
use glam::Vec3;
use std::collections::BTreeMap;

#[derive(Default, Clone, Debug)]
pub struct Mesh {
    pub positions: Vec<[f32; 3]>,
    pub normals: Vec<[f32; 3]>,
    pub indices: Vec<u32>,
}

fn key(p: [f32; 3]) -> [u32; 3] {
    p.map(|x| if x == 0. { 0 } else { x.to_bits() })
}

fn vertex(raw: &[u8]) -> Result<[f32; 3]> {
    let p = std::array::from_fn(|i| f32::from_le_bytes(raw[i * 4..i * 4 + 4].try_into().unwrap()));
    ensure!(p.iter().all(|v| v.is_finite()), "non-finite vertex in STL");
    Ok(p)
}

fn decode(bytes: &[u8]) -> Result<(Vec<[f32; 3]>, Vec<u32>)> {
    let count =
        u32::from_le_bytes(bytes.get(80..84).context("short binary STL")?.try_into()?) as usize;
    let faces = &bytes[84..];
    ensure!(
        count > 0 && faces.len() % 50 == 0 && faces.len() / 50 == count,
        "invalid binary STL face count"
    );
    let mut points = Vec::new();
    let mut map = BTreeMap::new();
    let mut indices = Vec::new();
    for face in faces.as_chunks::<50>().0 {
        let mut ids = [0u32; 3];
        for (id, raw) in ids.iter_mut().zip(face[12..48].as_chunks::<12>().0) {
            let p = vertex(raw)?;
            *id = *map.entry(key(p)).or_insert_with(|| {
                points.push(p);
                (points.len() - 1) as u32
            });
        }
        if ids[0] != ids[1] && ids[1] != ids[2] && ids[2] != ids[0] {
            indices.extend(ids);
        }
    }
    ensure!(!indices.is_empty(), "empty STL");
    Ok((points, indices))
}

pub fn read(bytes: &[u8]) -> Result<Mesh> {
    let (points, indices) = decode(bytes)?;
    let mut reduced = vec![0; indices.len()];
    let target = (indices.len() / 36).max(96) * 3;
    let idx = if target < indices.len() {
        let count = meshopt_rs::simplify::simplify(&mut reduced, &indices, &points, target, 0.008);
        &reduced[..count]
    } else {
        &indices[..]
    };
    surface(&points, idx)
}

pub(crate) fn surface(points: &[[f32; 3]], idx: &[u32]) -> Result<Mesh> {
    ensure!(
        idx.len() % 3 == 0 && idx.iter().all(|&i| (i as usize) < points.len()),
        "invalid triangle list"
    );
    let mut mesh = Mesh::default();
    let mut groups = vec![Vec::new(); points.len()];
    for tri in idx.as_chunks::<3>().0 {
        let [a, b, c] = tri.map(|i| Vec3::from_array(points[i as usize]));
        let Some(normal) = (b - a).cross(c - a).try_normalize() else {
            continue;
        };
        for &i in tri {
            let group = &mut groups[i as usize];
            let existing = group
                .iter()
                .find(|&&j| {
                    let prior = Vec3::from_array(mesh.normals[j]);
                    normal.dot(prior) > 0.65 * prior.length()
                })
                .copied();
            let slot = if let Some(slot) = existing {
                mesh.normals[slot] = (Vec3::from_array(mesh.normals[slot]) + normal).to_array();
                slot
            } else {
                let slot = mesh.positions.len();
                group.push(slot);
                mesh.positions.push(points[i as usize]);
                mesh.normals.push(normal.to_array());
                slot
            };
            mesh.indices.push(slot as u32);
        }
    }
    ensure!(!mesh.indices.is_empty(), "no usable triangles in STL");
    for n in &mut mesh.normals {
        *n = Vec3::from_array(*n).normalize().to_array();
    }
    Ok(mesh)
}
