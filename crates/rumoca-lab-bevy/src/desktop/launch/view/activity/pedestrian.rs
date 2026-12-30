//! Bind the Actor rig's glTF channels and wardrobe to the Modelica street projections.
use super::SimulationCamera;
use crate::launch::menu::wardrobe as w;
use bevy::{
    ecs::system::SystemParam,
    gltf::{GltfExtras, GltfMaterialName},
    mesh::{Indices, VertexAttributeValues},
    prelude::*,
    world_serialization::WorldInstanceReady,
};
use serde::Deserialize;
use std::collections::BTreeMap;

camera!(
    street_walker_joint,
    f64,
    [channel, phase, walking],
    [qx, qy, qz, qw]
);
camera!(
    street_walker_look,
    f64,
    [seed],
    [
        body, outfit, color, hair, brows, hairColor, skin, eyes, denim, shoes, complexion,
        alternate, jaw
    ]
);
camera!(
    street_walker_fabric,
    f32,
    [
        x, y, z, nx, ny, nz, outfit, cloth, ocular, iris, lash, jaw, body
    ],
    [fx, fy, fz, covered]
);

#[derive(Component)]
pub(in crate::launch) struct Walker {
    seed: u32,
    stride: [f64; 2],
    joints: Vec<(Entity, f64)>,
}

#[derive(Deserialize)]
struct Joint {
    channel: u8,
}

pub(super) fn joint(channel: f64, [phase, walking]: [f64; 2]) -> Quat {
    let q = street_walker_joint::project(channel, phase, walking);
    Quat::from_xyzw(q.qx as f32, q.qy as f32, q.qz as f32, q.qw as f32)
}

#[derive(Default)]
struct Surfaces {
    fitted: BTreeMap<(AssetId<Mesh>, Fit), Handle<Mesh>>,
    dyed: BTreeMap<(AssetId<StandardMaterial>, u32), Handle<StandardMaterial>>,
}

#[derive(Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord)]
struct Fit {
    outfit: u8,
    jaw: i8,
    body: u8,
}

impl Fit {
    fn new(name: &str, look: &street_walker_look::Output) -> Self {
        if name == w::SKIN_MATERIAL {
            return Self {
                outfit: look.outfit as u8,
                jaw: look.jaw as i8,
                body: look.body as u8,
            };
        }
        if w::SHIRTS.contains(&name) || name == "clothing_jeans" {
            return Self {
                body: look.body as u8,
                ..default()
            };
        }
        Self::default()
    }
}

#[derive(SystemParam)]
pub(in crate::launch) struct People<'w, 's> {
    extras: Query<'w, 's, &'static GltfExtras>,
    parts: Query<
        'w,
        's,
        (
            &'static mut Mesh3d,
            &'static mut MeshMaterial3d<StandardMaterial>,
            &'static GltfMaterialName,
        ),
    >,
    materials: ResMut<'w, Assets<StandardMaterial>>,
    meshes: ResMut<'w, Assets<Mesh>>,
    surfaces: Local<'s, Surfaces>,
}

type Objects<'w, 's, 'a, 'b> =
    Query<'w, 's, (&'a mut Transform, &'b mut Visibility), Without<SimulationCamera>>;

// SpawnScene runs after Update. Fit the rig before the raster pass takes
// ownership of its standard materials in the same frame's PostUpdate.
pub(in crate::launch) fn bind(
    ready: On<WorldInstanceReady>,
    mut walkers: Query<&mut Walker>,
    children: Query<&Children>,
    mut people: People,
    mut objects: Objects,
) {
    let Ok(mut walker) = walkers.get_mut(ready.entity) else {
        return;
    };
    let look = street_walker_look::project(f64::from(walker.seed));
    walker.joints.clear();
    for entity in children.iter_descendants(ready.entity) {
        if let Ok(extras) = people.extras.get(entity)
            && let Ok(j) = serde_json::from_str::<Joint>(&extras.value)
            && j.channel > 0
        {
            walker.joints.push((entity, f64::from(j.channel)));
        }
        people.dress(entity, &look, &mut objects);
    }
    walker.pose(&mut objects);
}

impl Walker {
    pub(super) fn new(seed: u32, stride: [f64; 2]) -> Self {
        Self {
            seed,
            stride,
            joints: Vec::new(),
        }
    }

    pub(super) fn update(&mut self, stride: [f64; 2], objects: &mut Objects) {
        self.stride = stride;
        self.pose(objects);
    }

    fn pose(&self, objects: &mut Objects) {
        for &(entity, channel) in &self.joints {
            if let Ok((mut transform, _)) = objects.get_mut(entity) {
                let rotation = joint(channel, self.stride);
                if transform.rotation != rotation {
                    transform.rotation = rotation;
                }
            }
        }
    }
}

impl People<'_, '_> {
    fn dress(&mut self, id: Entity, look: &street_walker_look::Output, objects: &mut Objects) {
        let Ok((mut geometry, mut material, name)) = self.parts.get_mut(id) else {
            return;
        };
        let name = name.0.as_str();
        let (visible, tint) = finish(name, look);
        if !visible {
            if let Ok((_, mut visibility)) = objects.get_mut(id) {
                *visibility = Visibility::Hidden;
            }
            return;
        }
        let meshes = &mut self.meshes;
        let kind = Fit::new(name, look);
        geometry.0 = self
            .surfaces
            .fitted
            .entry((geometry.0.id(), kind))
            .or_insert_with(|| {
                let Some(mut mesh) = meshes.get(&geometry.0).cloned() else {
                    return geometry.0.clone();
                };
                fit(&mut mesh, name, kind);
                meshes.add(mesh)
            })
            .clone();
        let Some(rgb) = tint else { return };
        let materials = &mut self.materials;
        material.0 = self
            .surfaces
            .dyed
            .entry((material.0.id(), rgb))
            .or_insert_with(|| {
                let Some(mut surface) = materials.get(&material.0).cloned() else {
                    return material.0.clone();
                };
                let [_, r, g, b] = rgb.to_be_bytes();
                surface.base_color = Color::srgb_u8(r, g, b);
                materials.add(surface)
            })
            .clone();
    }
}

fn finish(name: &str, look: &street_walker_look::Output) -> (bool, Option<u32>) {
    if w::SHIRTS.contains(&name) {
        return (
            name == w::SHIRTS[look.outfit as usize - 1],
            Some(if look.alternate > 0. {
                look.alternate as u32
            } else {
                w::SHIRT_COLORS[look.color as usize - 1]
            }),
        );
    }
    if w::HAIR_MESHES.contains(&name) {
        let mut slot = w::HAIR_CHOICES[look.hair as usize - 1];
        if slot == 0 {
            slot = w::DEFAULT_HAIR[look.body as usize - 1];
        }
        return (
            name == w::HAIR_MESHES[slot as usize - 1],
            Some(w::HAIR_COLORS[look.hairColor as usize - 1]),
        );
    }
    match name {
        "clothing_jeans" => (true, Some(look.denim as u32)),
        "clothing_shoes" => (true, Some(look.shoes as u32)),
        w::BROW_MATERIAL => (
            look.brows as u32 != w::HIDDEN_BROWS,
            Some(w::HAIR_COLORS[look.hairColor as usize - 1]),
        ),
        w::SKIN_MATERIAL => (
            true,
            Some(if look.complexion > 0. {
                look.complexion as u32
            } else {
                w::SKIN_COLORS[w::SKIN_CHOICES[look.skin as usize - 1] as usize - 1]
            }),
        ),
        w::EYE_MATERIAL => (true, Some(w::EYE_COLORS[look.eyes as usize - 1])),
        _ => (true, None),
    }
}

fn fit(mesh: &mut Mesh, name: &str, kind: Fit) {
    // Bevy expands GLBs without normals into unindexed flat triangles. Restore
    // shared vertices before fitting so adjacent panels keep a common seam.
    if mesh.indices().is_none() {
        mesh.remove_attribute(Mesh::ATTRIBUTE_NORMAL);
        mesh.merge_duplicate_vertices()
            .expect("indexed Actor surface");
    }
    mesh.compute_area_weighted_normals();
    if w::HAIR_MESHES.contains(&name) || matches!(name, w::BROW_MATERIAL | "clothing_shoes") {
        return;
    }
    let Some(VertexAttributeValues::Float32x3(positions)) =
        mesh.attribute(Mesh::ATTRIBUTE_POSITION)
    else {
        return;
    };
    let Some(VertexAttributeValues::Float32x3(normals)) = mesh.attribute(Mesh::ATTRIBUTE_NORMAL)
    else {
        return;
    };
    let cloth = w::SHIRTS.contains(&name) || name == "clothing_jeans";
    let ocular = matches!(name, w::EYE_MATERIAL | "Eye" | "Cornea");
    let samples = positions
        .iter()
        .zip(normals)
        .map(|(&[x, y, z], &[nx, ny, nz])| {
            street_walker_fabric::project(
                x,
                y,
                z,
                nx,
                ny,
                nz,
                f32::from(kind.outfit),
                cloth.into(),
                ocular.into(),
                (name == w::EYE_MATERIAL).into(),
                (name == "Eyelashes").into(),
                f32::from(kind.jaw),
                f32::from(kind.body),
            )
        })
        .collect::<Vec<_>>();
    let fitted = samples
        .iter()
        .map(|p| [p.fx, p.fy, p.fz])
        .collect::<Vec<_>>();
    mesh.insert_attribute(Mesh::ATTRIBUTE_POSITION, fitted);
    if kind.outfit != 0
        && let Some(indices) = mesh.indices()
    {
        let triangles: Vec<_> = indices.iter().collect();
        let visible = triangles
            .chunks_exact(3)
            .filter(|t| t.iter().any(|&i| samples[i].covered == 0.))
            .flatten()
            .map(|&index| index as u32)
            .collect();
        mesh.insert_indices(Indices::U32(visible));
    }
    mesh.compute_area_weighted_normals();
}

#[test]
fn scene_ready_fits_the_selected_shirt_and_poses_the_rig_before_material_sync() {
    use bevy::mesh::PrimitiveTopology;

    let mut app = App::new();
    app.init_resource::<Assets<StandardMaterial>>()
        .init_resource::<Assets<Mesh>>()
        .add_observer(bind);
    let world = app.world_mut();
    let root = world.spawn(Walker::new(1, [1., 1.])).id();
    let leg = world
        .spawn((
            ChildOf(root),
            Transform::default(),
            Visibility::Inherited,
            GltfExtras {
                value: r#"{"channel":3}"#.into(),
            },
        ))
        .id();
    // Two perpendicular panels of unequal area, as the web loader sees them.
    let panel = Mesh::new(PrimitiveTopology::TriangleList, default())
        .with_inserted_attribute(
            Mesh::ATTRIBUTE_POSITION,
            vec![[0., 0., 0.], [1., 0., 0.], [0., 1., 0.], [0., 0., 2.]],
        )
        .with_inserted_indices(Indices::U32(vec![0, 1, 2, 0, 3, 1]));
    let mesh = world.resource_mut::<Assets<Mesh>>().add(panel);
    let material = world
        .resource_mut::<Assets<StandardMaterial>>()
        .add(StandardMaterial::default());
    let [shirt, hoodie] = ["clothing_tshirt", "clothing_hoodie"].map(|name| {
        world
            .spawn((
                ChildOf(root),
                Mesh3d(mesh.clone()),
                MeshMaterial3d(material.clone()),
                GltfMaterialName(name.into()),
                Transform::default(),
                Visibility::Inherited,
            ))
            .id()
    });
    let instance_id = WorldInstanceSpawner::default().spawn_as_child(Handle::default(), root);
    app.add_systems(SpawnScene, move |mut commands: Commands| {
        commands.trigger(WorldInstanceReady {
            entity: root,
            instance_id,
        });
    });
    app.add_systems(PostUpdate, move |world: &mut World| {
        let dyed = world
            .entity_mut(hoodie)
            .take::<MeshMaterial3d<StandardMaterial>>()
            .unwrap();
        assert_ne!(dyed.0, material);
        assert_eq!(world.get::<Visibility>(shirt), Some(&Visibility::Hidden));
        assert_eq!(
            world.get::<Visibility>(hoodie),
            Some(&Visibility::Inherited)
        );
        let geometry = &world.get::<Mesh3d>(hoodie).unwrap().0;
        let fitted = world.resource::<Assets<Mesh>>().get(geometry).unwrap();
        let positions = fitted
            .attribute(Mesh::ATTRIBUTE_POSITION)
            .unwrap()
            .as_float3()
            .unwrap();
        assert!(
            Vec3::from(positions[0]).abs_diff_eq(Vec3::new(0., 0.008944272, 0.004472136), 1e-7)
        );
        assert_eq!(
            world.get::<Transform>(leg).unwrap().rotation,
            joint(3., [1., 1.])
        );
    });
    app.update();
}

#[test]
fn wardrobe_selects_one_top_and_coordinates_clothes_and_complexion() {
    let mut colors = std::collections::BTreeSet::new();
    for seed in 1..=32 {
        let look = street_walker_look::project(seed.into());
        let shirts: Vec<_> = w::SHIRTS
            .iter()
            .map(|m| finish(m, &look))
            .filter(|s| s.0)
            .collect();
        assert_eq!(shirts.len(), 1);
        colors.insert(shirts[0].1.unwrap());
        assert_eq!(
            finish("clothing_jeans", &look),
            (true, Some(look.denim as u32))
        );
        assert_eq!(
            finish("clothing_shoes", &look),
            (true, Some(look.shoes as u32))
        );
        assert!(finish(w::SKIN_MATERIAL, &look).1.is_some_and(|rgb| rgb > 0));
    }
    assert!(colors.len() > w::SHIRT_COLORS.len());
}
