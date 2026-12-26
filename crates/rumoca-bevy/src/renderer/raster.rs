use super::{RASTER, RenderMode, shader, surface_source};
use bevy::{
    pbr::{ExtendedMaterial, MaterialExtension},
    prelude::*,
    render::render_resource::AsBindGroup,
    shader::ShaderRef,
};
use std::collections::BTreeMap;

#[derive(Asset, TypePath, AsBindGroup, Clone, Debug, Default)]
struct Surface {}

impl MaterialExtension for Surface {
    fn fragment_shader() -> ShaderRef {
        RASTER.clone().into()
    }
}

type RasterMaterial = ExtendedMaterial<StandardMaterial, Surface>;

#[derive(Component)]
struct Original(Handle<StandardMaterial>);

pub(super) fn install(app: &mut App) {
    let source = include_str!("raster.wesl").replace("// MODEL_KERNELS", &surface_source());
    shader(app, &RASTER, "rumoca-bevy/raster.wesl", source);
    app.add_plugins(MaterialPlugin::<RasterMaterial>::default())
        .add_systems(PostUpdate, sync_surfaces.in_set(super::MaterialSync));
}

fn sync_surfaces(
    mut commands: Commands,
    mode: Res<RenderMode>,
    standard: Query<(Entity, &MeshMaterial3d<StandardMaterial>), With<Mesh3d>>,
    extended: Query<(Entity, &Original)>,
    sources: Res<Assets<StandardMaterial>>,
    mut materials: ResMut<Assets<RasterMaterial>>,
    mut cache: Local<BTreeMap<AssetId<StandardMaterial>, Handle<RasterMaterial>>>,
    mut changes: MessageReader<AssetEvent<StandardMaterial>>,
) {
    if *mode != RenderMode::Raster {
        if mode.is_changed() {
            for (entity, original) in &extended {
                commands.entity(entity)
                    .remove::<(MeshMaterial3d<RasterMaterial>, Original)>()
                    .insert(MeshMaterial3d(original.0.clone()));
            }
            cache.clear();
        }
        return;
    }

    for event in changes.read() {
        match *event {
            AssetEvent::Modified { id } => {
                if let Some(mut material) = cache.get(&id).and_then(|key| materials.get_mut(key))
                    && let Some(source) = sources.get(id) {
                    material.base = source.clone();
                }
            }
            AssetEvent::Removed { id } => { cache.remove(&id); }
            _ => {}
        }
    }
    for (entity, material) in &standard {
        let Some(source) = sources.get(&material.0) else { continue };
        let raster = cache.entry(material.id()).or_insert_with(|| {
            materials.add(ExtendedMaterial { base: source.clone(), extension: Surface::default() })
        });
        commands.entity(entity)
            .remove::<MeshMaterial3d<StandardMaterial>>()
            .insert((Original(material.0.clone()), MeshMaterial3d(raster.clone())));
    }
}
