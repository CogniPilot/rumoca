use super::{RASTER, RenderMode, WaterLevel, placed_sun, shader};
use bevy::{
    pbr::{ExtendedMaterial, Material, MaterialExtension},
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

// One shared update for the observation, four beam triples and the local sun.
type SurfaceFrame = [Vec4; 14];

#[derive(Resource)]
struct Lamps {
    buffer: Handle<ShaderBuffer>,
    last: SurfaceFrame,
}

impl FromWorld for Lamps {
    fn from_world(world: &mut World) -> Self {
        let last = SurfaceFrame::default();
        let buffer = world
            .resource_mut::<Assets<ShaderBuffer>>()
            .add(ShaderBuffer::from(last.to_vec()));
        Self { buffer, last }
    }
}

fn surface_frame(view: &crate::earth::EarthView) -> SurfaceFrame {
    let mut next = SurfaceFrame::default();
    let frame = &view.frame;
    if let Some(sun) = placed_sun(frame) {
        let count = (frame[7].z as usize).min(crate::earth::BODY_BEAMS);
        next[0] = Vec4::new(count as f32, frame[6].x, f32::from(frame[62].w <= 0.5), 1.);
        next[1..1 + count * 3].copy_from_slice(&frame[18..18 + count * 3]);
        next[13] = sun.extend(frame[60].w);
    }
    next
}

fn update_lamps(
    view: Res<crate::earth::EarthView>,
    mut lamps: ResMut<Lamps>,
    mut buffers: ResMut<Assets<ShaderBuffer>>,
) {
    let next = surface_frame(&view);
    if lamps.last != next
        && let Some(mut buffer) = buffers.get_mut(&lamps.buffer)
    {
        *buffer = ShaderBuffer::from(next.to_vec());
        lamps.last = next;
    }
}

fn surface_medium(level: WaterLevel, source: &StandardMaterial) -> Vec4 {
    // Only depth-prepass surfaces receive the Earth pass at their own depth.
    let prepass = matches!(
        source.alpha_mode,
        AlphaMode::Opaque | AlphaMode::Mask(_) | AlphaMode::AlphaToCoverage
    ) && !source.reads_view_transmission_texture();
    let mut medium = level.medium();
    medium.z = f32::from(prepass);
    medium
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
            material.extension.medium = surface_medium(*level, &material.base);
        }
    }
    for event in changes.read() {
        match *event {
            AssetEvent::Modified { id } => {
                if let Some(mut material) = cache.get(&id).and_then(|key| materials.get_mut(key))
                    && let Some(source) = sources.get(id)
                {
                    material.extension.medium = surface_medium(*level, source);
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
                    medium: surface_medium(*level, source),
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn weather_follows_the_active_eye_without_stale_sun_or_beams() {
        let mut view = crate::earth::EarthView::default();
        view.frame[1] = Vec4::new(0., 0.8, -0.6, 1.);
        view.frame[5].x = 1.;
        view.frame[6].x = 350.;
        view.frame[60].w = 17.;
        view.push_beam(Vec4::X, Vec4::Y, Vec4::Z);
        let above = surface_frame(&view);
        assert_eq!(above[0], Vec4::new(1., 350., 1., 1.));
        assert_eq!(&above[1..4], &[Vec4::X, Vec4::Y, Vec4::Z]);
        assert_eq!(above[13], Vec4::new(0., -0.6, -0.8, 17.));
        view.frame[62].w = 1.;
        view.frame[6].x = 800.;
        assert_eq!(surface_frame(&view)[0], Vec4::new(1., 800., 0., 1.));
        view.frame[1].w = 0.;
        assert_eq!(surface_frame(&view), SurfaceFrame::default());
    }

    #[test]
    fn only_depth_prepass_materials_get_the_air_overlay() {
        let level = WaterLevel(Some(-2.));
        let mut material = StandardMaterial::default();
        for mode in [
            AlphaMode::Opaque,
            AlphaMode::Mask(0.5),
            AlphaMode::AlphaToCoverage,
        ] {
            material.alpha_mode = mode;
            assert_eq!(surface_medium(level, &material), Vec4::new(-2., 1., 1., 0.));
        }
        material.alpha_mode = AlphaMode::Blend;
        assert_eq!(surface_medium(level, &material), Vec4::new(-2., 1., 0., 0.));
    }
}
