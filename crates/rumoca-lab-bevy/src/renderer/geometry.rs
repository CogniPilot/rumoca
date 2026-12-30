use super::hierarchy::{self, Bounds, Item, Node};
use bevy::{
    mesh::{Indices, PrimitiveTopology, VertexAttributeValues},
    prelude::*,
};
use std::{collections::BTreeMap, ops::Range};

pub(super) type Vertex = [[f32; 4]; 3];
pub(super) type Face = [u32; 4];

#[derive(Clone, Copy)]
pub(super) struct Geometry {
    pub root: u32,
    pub bounds: Bounds,
}

#[derive(Clone)]
pub(super) struct Slot {
    pub vertices: Range<usize>,
    pub faces: Range<usize>,
    pub nodes: Range<usize>,
    geometry: Geometry,
}

#[derive(Default)]
pub(super) struct MeshCache {
    pub vertices: Vec<Vertex>,
    pub faces: Vec<Face>,
    pub nodes: Vec<Node>,
    loaded: BTreeMap<AssetId<Mesh>, Option<Slot>>,
    scratch: Vec<Item<Face>>,
    subtree: Vec<Node>,
    pub patches: Vec<Slot>,
}

impl MeshCache {
    pub fn geometry(&mut self, handle: &Mesh3d, assets: &Assets<Mesh>) -> Option<Geometry> {
        let id = handle.id();
        if let Some(entry) = self.loaded.get(&id) {
            return entry.as_ref().map(|slot| slot.geometry);
        }
        let slot = self.append_mesh(assets.get(id)?);
        let result = slot.as_ref().map(|slot| slot.geometry);
        self.loaded.insert(id, slot);
        result
    }

    fn append_mesh(&mut self, mesh: &Mesh) -> Option<Slot> {
        let (points, indices) = source(mesh)?;
        let base = self.vertices.len();
        let first = self.faces.len();
        let root = self.nodes.len();
        let mut faces = Vec::new();
        triangles(points, indices, base as u32, &mut faces);
        let bounds = hierarchy::append(&mut faces, first as u32, &mut self.nodes)?;
        self.faces.extend(faces.iter().map(|face| face.value));
        self.vertices.extend(vertices(mesh, points));
        Some(Slot {
            geometry: Geometry {
                root: root as u32,
                bounds,
            },
            vertices: base..self.vertices.len(),
            faces: first..self.faces.len(),
            nodes: root..self.nodes.len(),
        })
    }

    /// A resized or removed asset requires repacking visible instances.
    /// Same-size deformations only replace the affected mesh's existing slots.
    pub fn refresh(&mut self, ids: &mut Vec<AssetId<Mesh>>, assets: &Assets<Mesh>) -> bool {
        self.patches.clear();
        ids.sort_unstable();
        ids.dedup();
        for id in ids.drain(..) {
            if self.refresh_one(id, assets).is_none() {
                *self = Self::default();
                return true;
            }
        }
        false
    }

    fn refresh_one(&mut self, id: AssetId<Mesh>, assets: &Assets<Mesh>) -> Option<()> {
        let Some(Some(slot)) = self.loaded.get_mut(&id) else {
            self.loaded.remove(&id);
            return Some(());
        };
        let mesh = assets.get(id)?;
        let (points, indices) = source(mesh)?;
        if points.len() != slot.vertices.len() {
            return None;
        }
        triangles(
            points,
            indices,
            slot.vertices.start as u32,
            &mut self.scratch,
        );
        if self.scratch.len() != slot.faces.len() {
            return None;
        }

        self.subtree.clear();
        slot.geometry.bounds = hierarchy::append_at(
            &mut self.scratch,
            slot.faces.start as u32,
            &mut self.subtree,
            slot.geometry.root,
        )?;
        let mut changed = replace(
            &mut self.vertices[slot.vertices.clone()],
            vertices(mesh, points),
        );
        changed |= replace(
            &mut self.faces[slot.faces.clone()],
            self.scratch.iter().map(|f| f.value),
        );
        changed |= replace(
            &mut self.nodes[slot.nodes.clone()],
            self.subtree.iter().copied(),
        );
        if changed {
            self.patches.push(slot.clone());
        }
        Some(())
    }
}

fn replace<T: PartialEq>(dest: &mut [T], source: impl Iterator<Item = T>) -> bool {
    let mut changed = false;
    for (old, new) in dest.iter_mut().zip(source) {
        if *old != new {
            *old = new;
            changed = true;
        }
    }
    changed
}

fn source(mesh: &Mesh) -> Option<(&[[f32; 3]], Option<&Indices>)> {
    if mesh.primitive_topology() != PrimitiveTopology::TriangleList {
        return None;
    }
    let VertexAttributeValues::Float32x3(points) =
        mesh.try_attribute(Mesh::ATTRIBUTE_POSITION).ok()?
    else {
        return None;
    };
    Some((points, mesh.try_indices_option().ok()?))
}

fn vertices<'a>(mesh: &'a Mesh, points: &'a [[f32; 3]]) -> impl Iterator<Item = Vertex> + 'a {
    let normals = mesh.try_attribute(Mesh::ATTRIBUTE_NORMAL).ok();
    let coords = mesh.try_attribute(Mesh::ATTRIBUTE_UV_0).ok();
    let colors = mesh.try_attribute(Mesh::ATTRIBUTE_COLOR).ok();
    points.iter().enumerate().map(move |(i, &[x, y, z])| {
        let [nx, ny, nz] = match normals {
            Some(VertexAttributeValues::Float32x3(values)) => {
                values.get(i).copied().unwrap_or_default()
            }
            _ => [0.; 3],
        };
        let [u, v] = match coords {
            Some(VertexAttributeValues::Float32x2(values)) => {
                values.get(i).copied().unwrap_or_default()
            }
            _ => [0.; 2],
        };
        let rgb = match colors {
            Some(VertexAttributeValues::Float32x4(values)) => {
                values.get(i).copied().unwrap_or([1.; 4])
            }
            Some(VertexAttributeValues::Unorm8x4(values)) => values
                .get(i)
                .copied()
                .unwrap_or([255; 4])
                .map(|c| c as f32 / 255.),
            _ => [1.; 4],
        };
        [[x, y, z, u], [nx, ny, nz, v], rgb]
    })
}

fn triangles(
    points: &[[f32; 3]],
    indices: Option<&Indices>,
    base: u32,
    faces: &mut Vec<Item<Face>>,
) {
    let count = indices.map_or(points.len(), Indices::len);
    let index = |i: usize| match indices {
        Some(Indices::U16(values)) => values[i] as u32,
        Some(Indices::U32(values)) => values[i],
        None => i as u32,
    };
    faces.clear();
    faces.reserve(count / 3);
    for i in 0..count / 3 {
        let ids = [index(i * 3), index(i * 3 + 1), index(i * 3 + 2)];
        if ids.iter().any(|&j| j as usize >= points.len()) {
            continue;
        }
        let [a, b, c] = ids.map(|j| Vec3::from(points[j as usize]));
        if !a.is_finite() || !b.is_finite() || !c.is_finite() {
            continue;
        }
        let bounds = Bounds {
            min: a.min(b).min(c),
            max: a.max(b).max(c),
        };
        faces.push(Item {
            bounds,
            value: [base + ids[0], base + ids[1], base + ids[2], 0],
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reuse_acceleration_for_instances_and_rebase_the_next_mesh() {
        let mut meshes = Assets::default();
        let cube = Mesh3d(meshes.add(Cuboid::default()));
        let plane = Mesh3d(meshes.add(Plane3d::default().mesh().size(4., 4.)));
        let mut cache = MeshCache::default();
        let a = cache.geometry(&cube, &meshes).unwrap();
        let b = cache.geometry(&cube, &meshes).unwrap();
        assert_eq!(a.root, b.root);
        assert_eq!(cache.faces.len(), 12);
        let next_vertex = cache.vertices.len();
        let ground = cache.geometry(&plane, &meshes).unwrap();
        assert_eq!(cache.faces.len(), 14);
        assert!(cache.faces[12][0] as usize >= next_vertex);
        assert_eq!(cache.nodes[ground.root as usize][1][3], 12);
    }

    #[test]
    fn triangles_support_unindexed_meshes_and_ignore_out_of_range_indices() {
        let points = [[0., 0., 0.], [1., 0., 0.], [0., 0., 1.]];
        let mut faces = Vec::new();
        triangles(&points, None, 7, &mut faces);
        assert_eq!(faces[0].value, [7, 8, 9, 0]);
        let indices = Indices::U16(vec![0, 1, 2, 0, 1, 99]);
        triangles(&points, Some(&indices), 0, &mut faces);
        assert_eq!(faces.len(), 1);
    }

    #[test]
    fn streamed_geometry_matches_a_fresh_tree_without_rebuilding_its_neighbors() {
        let mut assets = Assets::default();
        let ground = Mesh3d(assets.add(Plane3d::default().mesh().size(10., 10.)));
        let sail = Mesh3d(assets.add(Cuboid::default()));
        let hull = Mesh3d(assets.add(Cuboid::default()));
        let build = |assets: &Assets<Mesh>| {
            let mut cache = MeshCache::default();
            for mesh in [&ground, &sail, &hull] {
                cache.geometry(mesh, assets).unwrap();
            }
            cache
        };
        let mut cache = build(&assets);
        let buffers = (
            cache.vertices.as_ptr(),
            cache.faces.as_ptr(),
            cache.nodes.as_ptr(),
        );
        let original = cache.geometry(&sail, &assets).unwrap();
        for frame in 1..=32 {
            let mut mesh = assets.get_mut(sail.id()).unwrap();
            let VertexAttributeValues::Float32x3(points) =
                mesh.attribute_mut(Mesh::ATTRIBUTE_POSITION).unwrap()
            else {
                unreachable!()
            };
            points[0][1] = frame as f32;
            mesh.compute_normals();
            drop(mesh);
            assert!(!cache.refresh(&mut vec![sail.id(), sail.id()], &assets));
            assert_eq!(cache.patches.len(), 1);
            let actual = cache.geometry(&sail, &assets).unwrap();
            assert_eq!(actual.root, original.root);
            assert_eq!(actual.bounds.max.y, frame as f32);
            let expected = build(&assets);
            assert_eq!(cache.vertices, expected.vertices);
            assert_eq!(cache.faces, expected.faces);
            assert_eq!(cache.nodes, expected.nodes);
            assert_eq!(
                buffers,
                (
                    cache.vertices.as_ptr(),
                    cache.faces.as_ptr(),
                    cache.nodes.as_ptr()
                )
            );
        }
        assert!(!cache.refresh(&mut vec![sail.id()], &assets));
        assert!(cache.patches.is_empty());
    }

    #[test]
    fn removed_resized_and_previously_unsupported_meshes_do_not_reuse_stale_slots() {
        let mut assets = Assets::default();
        let mesh = Mesh3d(assets.add(Cuboid::default()));
        let id = mesh.id();
        let mut cache = MeshCache::default();
        cache.geometry(&mesh, &assets).unwrap();
        assets
            .insert(id, Plane3d::default().mesh().size(1., 1.).build())
            .unwrap();
        assert!(cache.refresh(&mut vec![id], &assets));
        cache.geometry(&mesh, &assets).unwrap();
        assert_eq!(cache.faces.len(), 2);
        assets
            .get_mut(id)
            .unwrap()
            .remove_attribute(Mesh::ATTRIBUTE_POSITION);
        assert!(cache.refresh(&mut vec![id], &assets));
        assert!(cache.geometry(&mesh, &assets).is_none());
        assets.insert(id, Mesh::from(Cuboid::default())).unwrap();
        cache.refresh(&mut vec![id], &assets);
        assert!(cache.geometry(&mesh, &assets).is_some());
        assets.remove(id);
        assert!(cache.refresh(&mut vec![id], &assets));
        assert!(cache.geometry(&mesh, &assets).is_none());
        assert!(cache.vertices.is_empty() && cache.faces.is_empty() && cache.nodes.is_empty());
    }
}
