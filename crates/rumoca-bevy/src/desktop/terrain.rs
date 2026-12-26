use bevy::{
    ecs::system::SystemParam,
    math::Affine3A,
    picking::mesh_picking::ray_cast::{Backfaces, ray_mesh_intersection},
    prelude::*,
};
use std::collections::BTreeMap;

#[derive(serde::Deserialize, Default)]
#[serde(rename_all = "camelCase", default)]
pub struct Surfaces {
    pub support_surfaces: Vec<String>,
}

#[derive(SystemParam)]
pub struct Scenery<'w, 's> {
    rendered: Query<'w, 's, (Entity, &'static Mesh3d, &'static GlobalTransform)>,
    parents: Query<'w, 's, &'static ChildOf>,
    names: Query<'w, 's, &'static Name>,
    meshes: Res<'w, Assets<Mesh>>,
}

impl Scenery<'_, '_> {
    pub fn ground(&self, surfaces: &Surfaces, origin: &GlobalTransform) -> Option<Ground> {
        let mut ground = Ground::default();
        for (id, handle, world) in &self.rendered {
            let walkable = std::iter::once(id)
                .chain(self.parents.iter_ancestors(id))
                .any(|entity| {
                    self.names.get(entity).is_ok_and(|name| {
                        surfaces.support_surfaces.iter().any(|s| s == name.as_str())
                    })
                });
            if walkable && let Some(mesh) = self.meshes.get(handle) {
                ground.insert_mesh(mesh, &world.reparented_to(origin).into());
            }
        }
        (!ground.cells.is_empty()).then_some(ground)
    }
}

// Walkable geometry is static. Each cell keeps the same world-space
// triangles that the scene-wide ray cast would test at that location.
#[derive(Resource, Default)]
pub struct Ground {
    cells: BTreeMap<(i32, i32), Vec<[f32; 3]>>,
}

impl Ground {
    pub fn insert_mesh(&mut self, mesh: &Mesh, world: &GlobalTransform) {
        if let Ok(triangles) = mesh.triangles() {
            for triangle in triangles {
                self.insert(
                    triangle
                        .vertices
                        .map(|position| world.transform_point(position)),
                );
            }
        } else if let Some(positions) = mesh
            .attribute(Mesh::ATTRIBUTE_POSITION)
            .and_then(|v| v.as_float3())
        {
            for triangle in positions.chunks_exact(3) {
                self.insert(
                    [triangle[0], triangle[1], triangle[2]]
                        .map(|p| world.transform_point(p.into())),
                );
            }
        }
    }

    pub fn insert(&mut self, vertices: [Vec3; 3]) {
        let min = vertices[0].min(vertices[1]).min(vertices[2]);
        let max = vertices[0].max(vertices[1]).max(vertices[2]);
        let (x0, z0) = cell(min);
        let (x1, z1) = cell(max);
        let positions = vertices.map(|v| v.to_array());
        for x in x0..=x1 {
            for z in z0..=z1 {
                self.cells.entry((x, z)).or_default().extend(positions);
            }
        }
    }

    pub fn height(&self, origin: Vec3) -> f32 {
        self.cells
            .get(&cell(origin))
            .and_then(|positions| {
                ray_mesh_intersection::<usize>(
                    Ray3d::new(origin, Dir3::NEG_Y),
                    &Affine3A::IDENTITY,
                    positions,
                    None,
                    None,
                    None,
                    Backfaces::Cull,
                )
            })
            .map_or(0.0, |hit| hit.point.y)
    }
}

fn cell(point: Vec3) -> (i32, i32) {
    const WIDTH: f32 = 4.0;
    (
        (point.x / WIDTH).floor() as i32,
        (point.z / WIDTH).floor() as i32,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn city_index_preserves_curb_edges_and_nearest_surface() {
        let mut ground = Ground::default();
        ground.insert([
            Vec3::new(-5.0, 0.05, -5.0),
            Vec3::new(6.0, 0.05, 6.0),
            Vec3::new(6.0, 0.05, -5.0),
        ]);
        ground.insert([
            Vec3::new(4.0, 0.15, -5.0),
            Vec3::new(6.0, 0.15, 6.0),
            Vec3::new(6.0, 0.15, -5.0),
        ]);
        assert!((ground.height(Vec3::new(3.99, 0.2, -4.99)) - 0.05).abs() < 1e-6);
        assert!((ground.height(Vec3::new(4.1, 0.2, -4.99)) - 0.15).abs() < 1e-6);
        assert!((ground.height(Vec3::new(4.1, 0.1, -4.99)) - 0.05).abs() < 1e-6);
        assert_eq!(ground.height(Vec3::new(12.0, 1.0, 0.0)), 0.0);
    }
}
