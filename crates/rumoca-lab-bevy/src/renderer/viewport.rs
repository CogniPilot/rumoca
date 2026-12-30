use super::{
    RenderMode,
    geometry::MeshCache,
    hierarchy::{self, Item, Node},
    shader,
    textures::Textures,
};
use crate::earth::EarthMaterial;
use bevy::{
    asset::uuid_handle,
    camera::visibility::{NoFrustumCulling, RenderLayers, VisibilitySystems},
    color::ColorToComponents,
    light::{NotShadowCaster, NotShadowReceiver},
    prelude::*,
    render::{
        Extract, ExtractSchedule, RenderApp,
        render_asset::RenderAssets,
        render_resource::AsBindGroup,
        renderer::{RenderDevice, RenderQueue},
        storage::{GpuShaderBuffer, ShaderBuffer},
    },
    shader::ShaderRef,
    transform::TransformSystems,
};
use std::ops::Range;

const VIEW_SHADER: Handle<Shader> = uuid_handle!("6558c0f2-1d79-402f-8f5a-60641a514004");
const VIEW_LAYER: usize = 31;

#[derive(Asset, TypePath, AsBindGroup, Debug, Clone)]
struct Viewport {
    #[uniform(0)]
    sun: Vec4,
    #[storage(1, read_only)]
    vertices: Handle<ShaderBuffer>,
    #[storage(2, read_only)]
    faces: Handle<ShaderBuffer>,
    #[storage(3, read_only)]
    geometry: Handle<ShaderBuffer>,
    #[storage(4, read_only)]
    instances: Handle<ShaderBuffer>,
    #[storage(5, read_only)]
    tree: Handle<ShaderBuffer>,
    #[texture(6, dimension = "2d_array")]
    #[sampler(7)]
    colors: Handle<Image>,
    #[uniform(8)]
    earth: [Vec4; crate::earth::FRAME_ROWS],
    #[texture(9, dimension = "3d")]
    #[sampler(10)]
    field: Handle<Image>,
    #[texture(11)]
    #[sampler(12)]
    atlas: Handle<Image>,
    #[texture(13, sample_type = "u_int")]
    catalog: Handle<Image>,
    #[texture(14, sample_type = "u_int")]
    lamps: Handle<Image>,
    #[uniform(15)]
    medium: Vec4,
}

impl Material for Viewport {
    fn vertex_shader() -> ShaderRef {
        VIEW_SHADER.clone().into()
    }
    fn fragment_shader() -> ShaderRef {
        VIEW_SHADER.clone().into()
    }
    fn enable_prepass() -> bool {
        false
    }
    fn enable_shadows() -> bool {
        false
    }
}

pub(super) fn install(app: &mut App) {
    let source = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/viewport.wesl"
    ));
    shader(app, &VIEW_SHADER, "rumoca-lab-bevy/viewport.wesl", source);
    app.sub_app_mut(RenderApp)
        .add_systems(ExtractSchedule, upload_edits);
    app.add_plugins(MaterialPlugin::<Viewport>::default())
        .init_resource::<MeshEdits>()
        .add_systems(First, MeshEdits::clear)
        .init_resource::<super::TextureLayers>()
        .add_systems(Startup, setup)
        .add_systems(
            PostUpdate,
            update
                .after(TransformSystems::Propagate)
                .after(VisibilitySystems::VisibilityPropagate)
                .after(super::MaterialSync)
                .before(bevy::asset::AssetEventSystems),
        );
}

#[derive(Component)]
struct Screen(Viewport);

fn setup(
    mut commands: Commands,
    mut meshes: ResMut<Assets<Mesh>>,
    mut buffers: ResMut<Assets<ShaderBuffer>>,
    mut materials: ResMut<Assets<Viewport>>,
    mut images: ResMut<Assets<Image>>,
) {
    let mut blank = || buffers.add(ShaderBuffer::from(vec![[0u32; 4]; 6]));
    let earth = EarthMaterial::empty(&mut images);
    let view = Viewport {
        earth: earth.frame,
        field: earth.field,
        atlas: earth.atlas,
        catalog: earth.catalog,
        lamps: earth.lamps,
        medium: Vec4::ZERO,
        sun: Vec4::ZERO,
        vertices: blank(),
        faces: blank(),
        geometry: blank(),
        instances: blank(),
        tree: blank(),
        colors: images.add(Textures::default().array()),
    };
    commands.spawn((
        Screen(view.clone()),
        Mesh3d(meshes.add(Rectangle::new(2., 2.))),
        MeshMaterial3d(materials.add(view)),
        RenderLayers::layer(VIEW_LAYER),
        NoFrustumCulling,
        NotShadowCaster,
        NotShadowReceiver,
        Pickable::IGNORE,
    ));
}

/// Transparent, depth-tested draws shared by the mesh and ray cameras.
pub fn shared_layers() -> RenderLayers {
    RenderLayers::default().with(VIEW_LAYER)
}

pub(super) fn camera_layers(mode: RenderMode) -> RenderLayers {
    match mode {
        RenderMode::Bevy => RenderLayers::default(),
        RenderMode::Raster => shared_layers(),
        RenderMode::Ray => RenderLayers::layer(VIEW_LAYER),
    }
}

#[test]
fn all_cameras_see_transparent_water_but_only_ray_and_raster_see_the_viewport() {
    let viewport = RenderLayers::layer(VIEW_LAYER);
    for mode in [RenderMode::Bevy, RenderMode::Raster, RenderMode::Ray] {
        let camera = camera_layers(mode);
        assert!(camera.intersects(&shared_layers()));
        assert_eq!(camera.intersects(&viewport), mode != RenderMode::Bevy);
        assert_eq!(
            camera.intersects(&RenderLayers::default()),
            mode != RenderMode::Ray
        );
    }
}

/// Mesh streams commit before Bevy publishes the end-of-frame asset events.
/// Their current vertices must be traced with the current instance transforms.
#[derive(Default, Resource)]
pub struct MeshEdits {
    ids: Vec<AssetId<Mesh>>,
    writes: Vec<(AssetId<ShaderBuffer>, Range<usize>)>,
}

impl MeshEdits {
    fn clear(mut edits: ResMut<Self>) {
        edits.writes.clear();
        edits.ids.clear();
    }

    pub fn changed(&mut self, mesh: &Mesh3d) {
        self.ids.push(mesh.id());
    }

    fn patch<T: bytemuck::NoUninit>(
        &mut self,
        buffers: &mut Assets<ShaderBuffer>,
        handle: &Handle<ShaderBuffer>,
        range: Range<usize>,
        data: &[T],
    ) -> Option<()> {
        // A tracked mutation would re-upload the whole terrain. Mirror the
        // edited bytes in the CPU asset so device recovery sees them too.
        let dest = buffers.get_mut_untracked(handle)?.cast_slice_mut::<u8>()?;
        if dest.len() != size_of_val(data) {
            return None;
        }
        let bytes = range.start * size_of::<T>()..range.end * size_of::<T>();
        let src = bytemuck::cast_slice(data.get(range)?);
        let slice = dest.get_mut(bytes.clone())?;
        if slice != src {
            slice.copy_from_slice(src);
            self.writes.push((handle.id(), bytes));
        }
        Some(())
    }
}

fn upload_edits(
    edits: Extract<Res<MeshEdits>>,
    sources: Extract<Res<Assets<ShaderBuffer>>>,
    gpu: Res<RenderAssets<GpuShaderBuffer>>,
    queue: Res<RenderQueue>,
) {
    for (id, range) in &edits.writes {
        if let Some(dest) = gpu.get(*id)
            && let Some(bytes) = sources.get(*id).and_then(ShaderBuffer::cast_slice::<u8>)
            && bytes.len() as u64 == dest.buffer.size()
            && let Some(patch) = bytes.get(range.clone())
        {
            queue.write_buffer(&dest.buffer, range.start as u64, patch);
        }
    }
}

#[test]
fn normal_changes_patch_the_existing_vertex_buffer_without_moving_the_bounds() {
    let mut meshes = Assets::default();
    let ground = Mesh3d(meshes.add(Cuboid::default()));
    let stream = Mesh3d(meshes.add(Cuboid::default()));
    let mut cache = MeshCache::default();
    cache.geometry(&ground, &meshes).unwrap();
    let base = cache.vertices.len();
    let initial = cache.geometry(&stream, &meshes).unwrap();
    let mut buffers = Assets::default();
    let buffer = buffers.add(ShaderBuffer::from(cache.vertices.clone()));
    let mut edits = MeshEdits::default();
    let normals = vec![[0., 1., 0.]; cache.vertices.len() - base];
    meshes
        .get_mut(stream.id())
        .unwrap()
        .insert_attribute(Mesh::ATTRIBUTE_NORMAL, normals);
    edits.changed(&stream);
    assert!(!cache.refresh(&mut edits.ids, &meshes));
    assert_eq!(
        cache.geometry(&stream, &meshes).unwrap().bounds,
        initial.bounds
    );
    assert_eq!(cache.patches.len(), 1);
    let width = size_of::<super::geometry::Vertex>();
    let slot = &cache.patches[0];
    for _ in 0..2 {
        edits
            .patch(
                &mut buffers,
                &buffer,
                slot.vertices.clone(),
                &cache.vertices,
            )
            .unwrap();
    }
    assert_eq!(
        edits.writes,
        [(buffer.id(), base * width..cache.vertices.len() * width)]
    );
    let stored = buffers
        .get(&buffer)
        .unwrap()
        .cast_slice::<super::geometry::Vertex>()
        .unwrap();
    assert_eq!(stored, cache.vertices);
    buffers.remove(buffer.id());
    assert!(
        edits
            .patch(
                &mut buffers,
                &buffer,
                slot.vertices.clone(),
                &cache.vertices
            )
            .is_none()
    );
}

type Instance = [[f32; 4]; 6];

#[derive(Default)]
struct Cache {
    meshes: MeshCache,
    textures: Textures,
    objects: Vec<Item<Instance>>,
    previous: Vec<Item<Instance>>,
    tree: Vec<Node>,
    traced: bool,
}

type Objects<'w, 's> = Query<
    'w,
    's,
    (
        &'static Mesh3d,
        &'static MeshMaterial3d<StandardMaterial>,
        &'static GlobalTransform,
        &'static InheritedVisibility,
        Option<&'static RenderLayers>,
        Option<&'static bevy::mesh::MeshTag>,
    ),
>;

fn collect(
    cache: &mut Cache,
    objects: &Objects,
    meshes: &Assets<Mesh>,
    materials: &Assets<StandardMaterial>,
    images: &Assets<Image>,
) {
    cache.objects.clear();
    for (mesh, key, pose, visible, layers, tag) in objects {
        if !visible.get() || layers.is_some_and(|l| !l.intersects(&RenderLayers::default())) {
            continue;
        }
        let Some(material) = materials.get(key.id()) else {
            continue;
        };
        let mut tint = material.base_color.to_linear().to_f32_array();
        if let Some([r, g, b, 255]) = tag.map(|t| t.value.to_le_bytes()) {
            for (channel, multiplier) in tint.iter_mut().zip([r, g, b]) {
                *channel *= f32::from(multiplier) / 255.;
            }
        }
        if tint[3] < 0.02 {
            continue;
        }
        let Some(local) = cache.meshes.geometry(mesh, meshes) else {
            continue;
        };
        let transform = pose.to_matrix();
        if !transform.is_finite() || transform.determinant().abs() < 1e-12 {
            continue;
        }
        let [a, b, c, d] = transform.inverse().to_cols_array_2d();
        let tex = cache
            .textures
            .layer(material.base_color_texture.as_ref(), images);
        let threshold = match material.alpha_mode {
            AlphaMode::Mask(value) => value,
            AlphaMode::Opaque => 0.,
            _ => -0.02,
        };
        let emission = if material.unlit {
            1.
        } else {
            material
                .emissive
                .red
                .max(material.emissive.green)
                .max(material.emissive.blue)
        };
        let params = [local.root as f32, tex as f32, threshold, emission];
        cache.objects.push(Item {
            bounds: local.bounds.transformed(transform),
            value: [a, b, c, d, tint, params],
        });
    }
}

fn upload_instances(cache: &mut Cache, view: &mut Viewport, buffers: &mut Assets<ShaderBuffer>) {
    let resized = cache.previous.len() != cache.objects.len();
    cache.previous.clone_from(&cache.objects);
    cache.tree.clear();
    hierarchy::append(&mut cache.objects, 0, &mut cache.tree);
    if cache.objects.is_empty() {
        return;
    }
    if resized {
        view.instances = buffers.add(ShaderBuffer::from(
            cache
                .objects
                .iter()
                .map(|item| item.value)
                .collect::<Vec<_>>(),
        ));
        view.tree = buffers.add(ShaderBuffer::from(cache.tree.clone()));
    } else {
        {
            let mut objects = buffers.get_mut(&view.instances).unwrap();
            objects.clear();
            objects.extend(cache.objects.iter().map(|item| item.value));
        }
        let mut tree = buffers.get_mut(&view.tree).unwrap();
        tree.clear();
        tree.extend_from_slice(&cache.tree);
    }
}

fn upload_geometry(
    meshes: &MeshCache,
    view: &mut Viewport,
    buffers: &mut Assets<ShaderBuffer>,
    edits: &mut MeshEdits,
    repack: bool,
) {
    if meshes.faces.is_empty() {
        return;
    }
    if !repack
        && meshes
            .patches
            .iter()
            .try_for_each(|slot| {
                edits.patch(
                    buffers,
                    &view.vertices,
                    slot.vertices.clone(),
                    &meshes.vertices,
                )?;
                edits.patch(buffers, &view.faces, slot.faces.clone(), &meshes.faces)?;
                edits.patch(buffers, &view.geometry, slot.nodes.clone(), &meshes.nodes)
            })
            .is_some()
    {
        return;
    }
    edits.writes.clear();
    view.vertices = buffers.add(ShaderBuffer::from(meshes.vertices.clone()));
    view.faces = buffers.add(ShaderBuffer::from(meshes.faces.clone()));
    view.geometry = buffers.add(ShaderBuffer::from(meshes.nodes.clone()));
}

fn largest_binding(cache: &Cache) -> usize {
    let geometry = &cache.meshes;
    [
        size_of_val(geometry.vertices.as_slice()),
        size_of_val(geometry.faces.as_slice()),
        size_of_val(geometry.nodes.as_slice()),
        cache.objects.len() * size_of::<Instance>(),
    ]
    .into_iter()
    .max()
    .unwrap_or(0)
}

fn update(
    earth: Single<&MeshMaterial3d<EarthMaterial>, With<crate::earth::Sky>>,
    skies: Res<Assets<EarthMaterial>>,
    level: Res<super::WaterLevel>,
    mut mode: ResMut<RenderMode>,
    screen: Single<(&MeshMaterial3d<Viewport>, &Screen)>,
    device: Res<RenderDevice>,
    lights: Query<&GlobalTransform, With<DirectionalLight>>,
    objects: Objects,
    (meshes, mut events, mut edits): (
        Res<Assets<Mesh>>,
        MessageReader<AssetEvent<Mesh>>,
        ResMut<MeshEdits>,
    ),
    materials: Res<Assets<StandardMaterial>>,
    mut images: ResMut<Assets<Image>>,
    mut views: ResMut<Assets<Viewport>>,
    mut buffers: ResMut<Assets<ShaderBuffer>>,
    mut cache: Local<Cache>,
    mut layers: ResMut<super::TextureLayers>,
) {
    if *mode == RenderMode::Bevy && !cache.traced {
        return;
    }
    let tracing = *mode == RenderMode::Ray;
    let (key, blank) = *screen;
    let Some(sky) = skies.get(&earth.0) else {
        return;
    };
    let sun = super::placed_sun(&sky.frame)
        .or_else(|| lights.iter().next().map(|light| light.back().as_vec3()))
        .unwrap_or(Vec3::Y);
    let mut repack = false;
    let faces = cache.meshes.faces.len();
    let textures = cache.textures.len();
    if tracing {
        edits
            .ids
            .extend(events.read().filter_map(|event| match event {
                AssetEvent::Modified { id } | AssetEvent::Removed { id } => Some(*id),
                _ => None,
            }));
        repack = cache.meshes.refresh(&mut edits.ids, &meshes);
        collect(&mut cache, &objects, &meshes, &materials, &images);
        repack |= faces != cache.meshes.faces.len();
        if largest_binding(&cache) as u64 > device.limits().max_storage_buffer_binding_size as u64 {
            warn!("Ray tracing exceeds the GPU storage limit. Switching to Modelica raster.");
            *mode = RenderMode::Raster;
            *cache = Cache::default();
            *layers = default();
            *views.get_mut(key.id()).unwrap() = blank.0.clone();
            return;
        }
    }
    let light = sun.extend(if tracing && !cache.objects.is_empty() {
        1.
    } else {
        0.
    });
    let current = views.get(key.id()).unwrap();
    let instances_changed = tracing && cache.objects != cache.previous;
    let stable = !tracing
        || (!repack
            && cache.meshes.patches.is_empty()
            && !instances_changed
            && current.medium == level.medium()
            && current.earth == sky.frame
            && current.atlas == sky.atlas
            && current.field == sky.field
            && current.lamps == sky.lamps
            && current.catalog == sky.catalog);
    if cache.traced == tracing && current.sun == light && stable {
        return;
    }
    let mut view = views.get_mut(key.id()).unwrap();
    if !tracing {
        if cache.traced {
            *cache = Cache::default();
            *layers = default();
            *view = blank.0.clone();
        }
        view.sun = light;
        return;
    }
    view.sun = light;
    view.medium = level.medium();
    view.earth = sky.frame;
    view.field = sky.field.clone();
    view.atlas = sky.atlas.clone();
    view.catalog = sky.catalog.clone();
    view.lamps = sky.lamps.clone();
    cache.traced = true;
    upload_geometry(&cache.meshes, &mut view, &mut buffers, &mut edits, repack);
    if cache.textures.len() != textures {
        view.colors = images.add(cache.textures.array());
        *layers = cache.textures.destinations(view.colors.id());
    }
    if instances_changed {
        upload_instances(&mut cache, &mut view, &mut buffers);
    }
}
