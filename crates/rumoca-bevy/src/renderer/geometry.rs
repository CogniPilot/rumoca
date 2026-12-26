use super::hierarchy::{self, Bounds, Item, Node};
use bevy::{mesh::{Indices, PrimitiveTopology, VertexAttributeValues}, prelude::*};
use std::collections::BTreeMap;

pub(super) type Vertex = [[f32; 4]; 3];
pub(super) type Face = [u32; 4];

#[derive(Clone, Copy)]
pub(super) struct Geometry {
    pub root: u32,
    pub bounds: Bounds,
}

#[derive(Default)]
pub(super) struct MeshCache {
    pub vertices: Vec<Vertex>,
    pub faces: Vec<Face>,
    pub nodes: Vec<Node>,
    loaded: BTreeMap<AssetId<Mesh>, Option<Geometry>>,
}

impl MeshCache {
    pub fn geometry(&mut self, handle: &Mesh3d, assets: &Assets<Mesh>) -> Option<Geometry> {
        let id = handle.id();
        if let Some(entry) = self.loaded.get(&id) { return *entry; }
        let geometry = self.append_mesh(assets.get(id)?);
        self.loaded.insert(id, geometry);
        geometry
    }

    fn append_mesh(&mut self, mesh: &Mesh) -> Option<Geometry> {
        if mesh.primitive_topology() != PrimitiveTopology::TriangleList {return None;}
        let VertexAttributeValues::Float32x3(points) = mesh.try_attribute(Mesh::ATTRIBUTE_POSITION).ok()? else {
            return None
        };
        let indices = mesh.try_indices_option().ok()?;
        let base = self.vertices.len() as u32;
        let first = self.faces.len() as u32;
        let root = self.nodes.len() as u32;
        let mut faces = triangles(points, indices, base);
        let bounds = hierarchy::append(&mut faces, first, &mut self.nodes)?;
        self.faces.extend(faces.iter().map(|face| face.value));
        let normals = mesh.try_attribute(Mesh::ATTRIBUTE_NORMAL).ok();
        let coords = mesh.try_attribute(Mesh::ATTRIBUTE_UV_0).ok();
        let colors = mesh.try_attribute(Mesh::ATTRIBUTE_COLOR).ok();
        self.vertices.extend(points.iter().enumerate().map(|(i, &[x,y,z])| {
            let [nx,ny,nz] = match normals {
                Some(VertexAttributeValues::Float32x3(values)) => values[i],
                _ => [0.; 3],
            };
            let [u,v] = match coords {
                Some(VertexAttributeValues::Float32x2(values)) => values[i],
                _ => [0.; 2],
            };
            let rgb = match colors {
                Some(VertexAttributeValues::Float32x4(values)) => values[i],
                Some(VertexAttributeValues::Unorm8x4(values)) => values[i].map(|c| c as f32 / 255.),
                _ => [1.; 4],
            };
            [[x,y,z,u],[nx,ny,nz,v],rgb]
        }));
        Some(Geometry {root, bounds})
    }
}

fn triangles(points:&[[f32;3]], indices:Option<&Indices>, base:u32) -> Vec<Item<Face>> {
    let count = indices.map_or(points.len(), Indices::len);
    let index = |i:usize| match indices {
        Some(Indices::U16(values)) => values[i] as u32,
        Some(Indices::U32(values)) => values[i],
        None => i as u32,
    };
    let mut faces = Vec::with_capacity(count/3);
    for i in 0..count/3 {
        let ids = [index(i*3), index(i*3+1), index(i*3+2)];
        if ids.iter().any(|&j| j as usize >= points.len()) { continue; }
        let [a,b,c] = ids.map(|j| Vec3::from(points[j as usize]));
        if !a.is_finite() || !b.is_finite() || !c.is_finite() { continue; }
        let bounds = Bounds {min: a.min(b).min(c), max: a.max(b).max(c)};
        faces.push(Item { bounds, value: [base+ids[0], base+ids[1], base+ids[2], 0] });
    }
    faces
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reuse_acceleration_for_instances_and_rebase_the_next_mesh() {
        let mut meshes = Assets::default();
        let cube = Mesh3d(meshes.add(Cuboid::default()));
        let plane = Mesh3d(meshes.add(Plane3d::default().mesh().size(4.,4.)));
        let mut cache = MeshCache::default();
        let a = cache.geometry(&cube,&meshes).unwrap();
        let b = cache.geometry(&cube,&meshes).unwrap();
        assert_eq!(a.root,b.root);
        assert_eq!(cache.faces.len(),12);
        let next_vertex = cache.vertices.len();
        let ground = cache.geometry(&plane,&meshes).unwrap();
        assert_eq!(cache.faces.len(),14);
        assert!(cache.faces[12][0] as usize >= next_vertex);
        assert_eq!(cache.nodes[ground.root as usize][1][3], 12);
    }

    #[test]
    fn triangles_support_unindexed_meshes_and_ignore_out_of_range_indices() {
        let points = [[0.,0.,0.],[1.,0.,0.],[0.,0.,1.]];
        assert_eq!(triangles(&points,None,7)[0].value,[7,8,9,0]);
        let indices = Indices::U16(vec![0,1,2,0,1,99]);
        assert_eq!(triangles(&points,Some(&indices),0).len(),1);
    }
}
