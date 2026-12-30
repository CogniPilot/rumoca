use super::{RASTER, RenderMode, WaterLevel, shader};
use bevy::{
    pbr::{ExtendedMaterial, MaterialExtension},
    prelude::*,
    render::{render_resource::AsBindGroup, storage::ShaderBuffer},
    shader::ShaderRef,
};
use std::collections::BTreeMap;

#[derive(Asset, TypePath, AsBindGroup, Clone, Debug, Default)]
struct Surface {
    #[uniform(100)]
    medium: Vec4,
    #[storage(101, read_only)]
    lamps: Handle<ShaderBuffer>,
}

#[derive(Resource)]
struct Lamps {
    buffer: Handle<ShaderBuffer>,
    last: [Vec4; 13],
}

impl FromWorld for Lamps {
    fn from_world(world: &mut World) -> Self {
        let last = [Vec4::ZERO; 13];
        let buffer = world
            .resource_mut::<Assets<ShaderBuffer>>()
            .add(ShaderBuffer::from(last.to_vec()));
        Self { buffer, last }
    }
}

fn update_lamps(
    view: Option<Res<crate::earth::EarthView>>,
    mut lamps: ResMut<Lamps>,
    mut buffers: ResMut<Assets<ShaderBuffer>>,
) {
    let mut next = [Vec4::ZERO; 13];
    if let Some(frame) = view.as_deref().map(|view| &view.frame) {
        let count = (frame[7].z as usize).min(4);
        next[0].x = count as f32;
        next[1..1 + count * 3].copy_from_slice(&frame[18..18 + count * 3]);
    }
    if lamps.last != next
        && let Some(mut buffer) = buffers.get_mut(&lamps.buffer)
    {
        *buffer = ShaderBuffer::from(next.to_vec());
        lamps.last = next;
    }
}

impl MaterialExtension for Surface {
    fn fragment_shader() -> ShaderRef {
        RASTER.clone().into()
    }
}

type RasterMaterial = ExtendedMaterial<StandardMaterial, Surface>;

#[derive(Component)]
struct Original(Handle<StandardMaterial>);

pub(super) fn install(app: &mut App) {
    let source = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/raster.wesl"
    ));
    shader(app, &RASTER, "rumoca-lab-bevy/raster.wesl", source);
    app.add_plugins(MaterialPlugin::<RasterMaterial>::default())
        .init_resource::<Lamps>()
        .add_systems(
            PostUpdate,
            (sync_surfaces, update_lamps).in_set(super::MaterialSync),
        );
}

fn sync_surfaces(
    mut commands: Commands,
    mode: Res<RenderMode>,
    level: Res<WaterLevel>,
    lamps: Res<Lamps>,
    standard: Query<(Entity, &MeshMaterial3d<StandardMaterial>), With<Mesh3d>>,
    extended: Query<(Entity, &Original)>,
    sources: Res<Assets<StandardMaterial>>,
    mut materials: ResMut<Assets<RasterMaterial>>,
    mut cache: Local<BTreeMap<AssetId<StandardMaterial>, Handle<RasterMaterial>>>,
    mut changes: MessageReader<AssetEvent<StandardMaterial>>,
) {
    if *mode != RenderMode::Raster && (*mode != RenderMode::Bevy || level.0.is_none()) {
        if mode.is_changed() || level.is_changed() {
            for (entity, original) in &extended {
                commands
                    .entity(entity)
                    .remove::<(MeshMaterial3d<RasterMaterial>, Original)>()
                    .insert(MeshMaterial3d(original.0.clone()));
            }
            cache.clear();
        }
        return;
    }

    if level.is_changed() {
        for (_, material) in materials.iter_mut() {
            material.extension.medium = level.medium();
        }
    }
    for event in changes.read() {
        match *event {
            AssetEvent::Modified { id } => {
                if let Some(mut material) = cache.get(&id).and_then(|key| materials.get_mut(key))
                    && let Some(source) = sources.get(id)
                {
                    material.base = source.clone();
                }
            }
            AssetEvent::Removed { id } => {
                cache.remove(&id);
            }
            _ => {}
        }
    }
    for (entity, material) in &standard {
        let Some(source) = sources.get(&material.0) else {
            continue;
        };
        let raster = cache.entry(material.id()).or_insert_with(|| {
            materials.add(ExtendedMaterial {
                base: source.clone(),
                extension: Surface {
                    medium: level.medium(),
                    lamps: lamps.buffer.clone(),
                },
            })
        });
        commands
            .entity(entity)
            .remove::<MeshMaterial3d<StandardMaterial>>()
            .insert((Original(material.0.clone()), MeshMaterial3d(raster.clone())));
    }
}
