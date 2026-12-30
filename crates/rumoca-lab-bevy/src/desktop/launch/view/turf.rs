//! Feed the shared lawn sampler the same primitives as the visible survey.
use super::{Catalog, Content, Picker, SceneryTile, Screen, SimulationCamera, tiles::Pending};
use bevy::{
    asset::RenderAssetUsages,
    camera::visibility::VisibilitySystems,
    ecs::system::SystemParam,
    gltf::{GltfMaterialExtras, GltfMaterialName},
    light::NotShadowCaster,
    mesh::{Indices, PrimitiveTopology, VertexAttributeValues},
    prelude::*,
    transform::TransformSystems,
    world_serialization::WorldInstanceReady,
};
use rumoca_lab::scenery::turf::{Turf, TurfPatch};
use rumoca_lab_bevy::renderer::ScenerySync;
use std::collections::{BTreeMap, BTreeSet};

pub(in crate::launch) fn register(app: &mut App) {
    app.add_observer(bind).add_systems(
        PostUpdate,
        update
            .after(TransformSystems::Propagate)
            .before(ScenerySync)
            .before(VisibilitySystems::CalculateBounds),
    );
}

#[derive(Component)]
struct Source(Entity);

#[derive(Component)]
pub(super) struct StaticLayer;

fn bind(
    ready: On<WorldInstanceReady>,
    mut commands: Commands,
    layers: Query<(), Or<(With<StaticLayer>, With<SceneryTile>)>>,
    children: Query<&Children>,
    materials: Query<&GltfMaterialName, With<Mesh3d>>,
) {
    let root = ready.entity;
    if !layers.contains(root) {
        return;
    }
    for child in children.iter_descendants(root) {
        if let Ok(name) = materials.get(child)
            && Turf::accepts(&name.0)
        {
            commands.entity(child).insert(Source(root));
        }
    }
}

type ChangedSource = (
    With<Source>,
    Or<(
        Added<Source>,
        Changed<Mesh3d>,
        AssetChanged<Mesh3d>,
        Changed<GltfMaterialName>,
        Changed<GlobalTransform>,
    )>,
);

#[derive(SystemParam)]
struct Sources<'w, 's> {
    removed: RemovedComponents<'w, 's, Source>,
    changed: Query<'w, 's, Entity, ChangedSource>,
    pending: Query<'w, 's, (), With<Pending>>,
    inputs: Query<
        'w,
        's,
        (
            &'static Source,
            &'static Mesh3d,
            &'static GltfMaterialName,
            &'static GlobalTransform,
        ),
    >,
}

#[derive(Default)]
struct Field {
    site: (usize, usize),
    turf: Turf,
    waiting: BTreeSet<Entity>,
    patches: BTreeMap<String, Entity>,
    material: Option<Handle<StandardMaterial>>,
}

impl Sources<'_, '_> {
    fn sync(&mut self, field: &mut Field, meshes: &Assets<Mesh>) {
        // Free old indices first. Bevy can reuse one for a different instance
        // of the same glTF in the very frame the old tile leaves.
        for entity in self.removed.read() {
            field.waiting.remove(&entity);
            field.turf.remove(entity.index_u32());
        }
        for entity in &self.changed {
            field.turf.remove(entity.index_u32());
            field.waiting.insert(entity);
        }
        field.waiting.retain(|&entity| {
            let Ok((root, handle, name, world)) = self.inputs.get(entity) else {
                return false;
            };
            if self.pending.contains(root.0) {
                return true;
            }
            let Some(mesh) = meshes.get(handle) else {
                return true;
            };
            if Turf::accepts(&name.0)
                && let Err(error) =
                    ingest(&mut field.turf, entity.index_u32(), &name.0, mesh, world)
            {
                warn!("Could not sample survey material {}: {error}", name.0);
            }
            false
        });
    }
}

fn ingest(
    turf: &mut Turf,
    id: u32,
    material: &str,
    mesh: &Mesh,
    world: &GlobalTransform,
) -> Result<(), String> {
    if mesh.primitive_topology() != PrimitiveTopology::TriangleList {
        return Ok(());
    }
    let Ok(VertexAttributeValues::Float32x3(vertices)) =
        mesh.try_attribute(Mesh::ATTRIBUTE_POSITION)
    else {
        return Err("missing positions".into());
    };
    let transformed;
    let positions = if *world == GlobalTransform::IDENTITY {
        vertices.as_flattened()
    } else {
        transformed = vertices
            .iter()
            .map(|p| world.transform_point(Vec3::from(*p)).to_array())
            .collect::<Vec<_>>();
        transformed.as_flattened()
    };
    // Ground materials share a vertex buffer. Only the index list identifies
    // which side of the grass/paving boundary a triangle belongs to.
    let expanded;
    let indices: &[u32] = match mesh.try_indices_option().map_err(|e| e.to_string())? {
        Some(Indices::U16(short)) => {
            expanded = short.iter().copied().map(u32::from).collect::<Vec<_>>();
            &expanded
        }
        Some(Indices::U32(full)) => full,
        None => &[],
    };
    turf.add(id, material, positions, indices)
}

#[derive(SystemParam)]
struct Assets3d<'w> {
    meshes: ResMut<'w, Assets<Mesh>>,
    materials: ResMut<'w, Assets<StandardMaterial>>,
}

fn blades(patch: TurfPatch) -> Mesh {
    Mesh::new(
        PrimitiveTopology::TriangleList,
        RenderAssetUsages::default(),
    )
    .with_inserted_attribute(
        Mesh::ATTRIBUTE_POSITION,
        patch.positions.as_chunks::<3>().0.to_vec(),
    )
    .with_inserted_attribute(
        Mesh::ATTRIBUTE_NORMAL,
        patch.normals.as_chunks::<3>().0.to_vec(),
    )
    .with_inserted_attribute(
        Mesh::ATTRIBUTE_COLOR,
        patch.colors.as_chunks::<4>().0.to_vec(),
    )
    .with_inserted_attribute(Mesh::ATTRIBUTE_UV_0, patch.uv.as_chunks::<2>().0.to_vec())
    .with_inserted_indices(Indices::U32(patch.indices))
}

impl Field {
    fn apply(&mut self, mut patch: TurfPatch, commands: &mut Commands, assets: &mut Assets3d) {
        let key = std::mem::take(&mut patch.key);
        if patch.positions.is_empty() {
            if let Some(entity) = self.patches.remove(&key) {
                commands.entity(entity).despawn();
            }
            return;
        }
        let mesh = Mesh3d(assets.meshes.add(blades(patch)));
        if let Some(&entity) = self.patches.get(&key) {
            commands.entity(entity).insert(mesh);
            return;
        }
        let material = self.material.get_or_insert_with(|| {
            assets.materials.add(StandardMaterial {
                cull_mode: None,
                // The upward normals describe the whole tuft, including its back faces.
                double_sided: false,
                ..default()
            })
        });
        let entity = commands
            .spawn((
                Content,
                mesh,
                MeshMaterial3d(material.clone()),
                GltfMaterialName("Lawn sprouts".into()),
                GltfMaterialExtras {
                    value: r#"{"treeMotion":3}"#.into(),
                },
                NotShadowCaster,
            ))
            .id();
        self.patches.insert(key, entity);
    }
}

fn update(
    mut commands: Commands,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    camera: Single<&Transform, With<SimulationCamera>>,
    mut sources: Sources,
    mut assets: Assets3d,
    mut active: Local<Option<Field>>,
) {
    // view::spawn owns Content teardown on a world or spawn change.
    if picker.screen != Screen::Running || catalog.worlds[picker.world].tiles.is_empty() {
        *active = None;
        return;
    }
    let site = (picker.world, picker.point);
    if active.as_ref().is_some_and(|field| field.site != site) {
        *active = None;
    }
    let field = active.get_or_insert_with(|| Field { site, ..default() });
    sources.sync(field, &assets.meshes);
    let eye = camera.translation;
    for patch in field.turf.update(eye.x, eye.y, eye.z) {
        field.apply(patch, &mut commands, &mut assets);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bevy::{ecs::system::SystemState, world_serialization::WorldInstanceSpawner};

    #[test]
    fn only_survey_layers_register_shared_primitive_instances() {
        let mut world = World::new();
        world.add_observer(bind);
        let mut spawn = |layer| {
            let mut root = world.spawn(Content);
            if layer {
                root.insert(StaticLayer);
            }
            let root = root.id();
            let [grass, road, glass] = ["Lawn", "Asphalt", "Window glass"].map(|name| {
                world
                    .spawn((
                        ChildOf(root),
                        Mesh3d::default(),
                        GltfMaterialName(name.into()),
                    ))
                    .id()
            });
            let instance_id =
                WorldInstanceSpawner::default().spawn_as_child(Handle::default(), root);
            world.trigger(WorldInstanceReady {
                entity: root,
                instance_id,
            });
            world.flush();
            assert_eq!(world.get::<Source>(grass).is_some(), layer);
            assert_eq!(world.get::<Source>(road).is_some(), layer);
            assert!(world.get::<Source>(glass).is_none());
            grass
        };
        spawn(false);
        let a = spawn(true);
        let b = spawn(true);
        assert_ne!(a.index_u32(), b.index_u32());
    }

    #[test]
    fn promoted_ground_is_masked_and_revealed_by_a_shared_mesh_instance() {
        let mut world = World::new();
        let mut meshes = Assets::<Mesh>::default();
        let mesh = Mesh::new(
            PrimitiveTopology::TriangleList,
            RenderAssetUsages::default(),
        )
        .with_inserted_attribute(
            Mesh::ATTRIBUTE_POSITION,
            vec![[0_f32, 0., 0.], [0., 0., 4.], [4., 0., 0.], [4., 0., 4.]],
        )
        .with_inserted_indices(Indices::U16(vec![0, 1, 2]));
        let handle = meshes.add(mesh);
        let layer = world.spawn(Pending::Spawning).id();
        let primitive = |name: &str| {
            (
                Source(layer),
                Mesh3d(handle.clone()),
                GltfMaterialName(name.into()),
                GlobalTransform::from_translation(Vec3::new(40., 15., -32.)),
            )
        };
        let lawn = world.spawn(primitive("Lawn")).id();
        let mut state = SystemState::<Sources>::new(&mut world);
        let mut field = Field::default();
        let mut sync = |world: &mut World| {
            state.get_mut(world).unwrap().sync(&mut field, &meshes);
            let mut patches = Vec::new();
            for _ in 0..4 {
                patches.extend(field.turf.update(41., 16., -31.));
            }
            patches
        };
        assert!(sync(&mut world).is_empty());
        world.entity_mut(layer).remove::<Pending>();
        let initial = sync(&mut world);
        let patch = initial.iter().find(|p| !p.positions.is_empty()).unwrap();
        assert_eq!(patch.positions[1], 15.);
        assert!(sync(&mut world).is_empty());
        let road = world.spawn(primitive("Asphalt")).id();
        let retire = sync(&mut world);
        assert!(
            retire
                .iter()
                .any(|p| p.key == patch.key && p.positions.is_empty())
        );
        world.despawn(road);
        assert!(
            sync(&mut world)
                .iter()
                .any(|p| p.positions == patch.positions)
        );
        world.despawn(lawn);
        assert!(
            sync(&mut world)
                .iter()
                .any(|p| p.key == patch.key && p.positions.is_empty())
        );
    }

    fn patch(key: &str) -> TurfPatch {
        TurfPatch {
            key: key.into(),
            positions: vec![0., 0., 0., 0.01, 0., 0., 0., 0.08, 0.01],
            indices: vec![0, 1, 2],
            uv: vec![0., 0.3, 0., 0.3, 0.08, 0.3],
            colors: [0.1, 0.4, 0.2, 1.].repeat(3),
            normals: [0., 1., 0.].repeat(3),
        }
    }

    #[test]
    fn patch_replacement_preserves_material_and_retires_with_its_key() {
        let mut world = World::new();
        world.init_resource::<Assets<Mesh>>();
        world.init_resource::<Assets<StandardMaterial>>();
        let mut field = Field::default();
        let mut state = SystemState::<(Commands, Assets3d)>::new(&mut world);
        let mut draw = |world: &mut World, patch: TurfPatch| {
            let key = patch.key.clone();
            {
                let (mut commands, mut assets) = state.get_mut(world).unwrap();
                field.apply(patch, &mut commands, &mut assets);
            }
            state.apply(world);
            field.patches.get(&key).copied()
        };
        let a = draw(&mut world, patch("a")).unwrap();
        let b = draw(&mut world, patch("b")).unwrap();
        let paint = |entity| {
            world
                .get::<MeshMaterial3d<StandardMaterial>>(entity)
                .unwrap()
                .id()
        };
        assert_eq!(paint(a), paint(b));
        let mat = world
            .resource::<Assets<StandardMaterial>>()
            .get(paint(a))
            .unwrap();
        assert!(!mat.double_sided && mat.cull_mode.is_none());
        assert!(world.get::<NotShadowCaster>(a).is_some());
        assert!(world.get::<bevy::light::NotShadowReceiver>(a).is_none());
        assert_eq!(world.get::<GltfMaterialName>(a).unwrap().0, "Lawn sprouts");
        let extras = &world.get::<GltfMaterialExtras>(a).unwrap().value;
        assert_eq!(
            serde_json::from_str::<serde_json::Value>(extras).unwrap(),
            serde_json::json!({"treeMotion": 3})
        );
        let old = world.get::<Mesh3d>(a).unwrap().id();
        let mesh = world.resource::<Assets<Mesh>>().get(old).unwrap();
        let Some(VertexAttributeValues::Float32x2(uv)) = mesh.attribute(Mesh::ATTRIBUTE_UV_0)
        else {
            panic!()
        };
        assert_eq!(uv[2], [0.08, 0.3]);
        assert_eq!(draw(&mut world, patch("a")), Some(a));
        assert_ne!(world.get::<Mesh3d>(a).unwrap().id(), old);
        let mut removed = patch("a");
        removed.positions.clear();
        assert_eq!(draw(&mut world, removed), None);
        assert!(world.get::<Mesh3d>(a).is_none());
        assert!(world.get::<Mesh3d>(b).is_some());
    }
}
