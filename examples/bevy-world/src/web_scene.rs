// Bevy draws the browser scene with its WebGPU rendering systems.
use crate::ocean_water::{OceanWaterMaterial, register_water};
use bevy::{
    asset::RenderAssetUsages,
    core_pipeline::tonemapping::Tonemapping,
    image::{ImageAddressMode, ImageSampler, ImageSamplerDescriptor},
    light::{
        CascadeShadowConfigBuilder, DirectionalLightShadowMap, NotShadowCaster, NotShadowReceiver,
    },
    mesh::Indices,
    prelude::*,
    render::{
        Render, RenderApp, RenderSystems,
        render_resource::{Extent3d, Face, PipelineCache, TextureDimension, TextureFormat},
    },
    winit::{UpdateMode, WinitSettings},
};
use std::{
    cell::{Cell, RefCell},
    collections::BTreeMap,
    time::Duration,
};
use wasm_bindgen::prelude::*;

struct Frame {
    camera: [f32; 24],
    poses: Vec<f32>,
}

struct Geometry {
    vertices: Vec<f32>,
    indices: Vec<u32>,
}

struct Appearance {
    values: [f32; 11],
    texture: u32,
}

struct Texture {
    bytes: Vec<u8>,
    width: u32,
    height: u32,
    wrap: [u32; 2],
}

#[derive(Default)]
struct Uploads {
    meshes: BTreeMap<u32, Geometry>,
    materials: BTreeMap<u32, Appearance>,
    textures: BTreeMap<u32, Texture>,
}

thread_local! {
    static UPLOADS: RefCell<Uploads> = RefCell::new(Uploads::default());
    static FRAME: RefCell<Option<Frame>> = const { RefCell::new(None) };
    static READY: Cell<bool> = const { Cell::new(false) };
    static SCENE_UPDATED: Cell<bool> = const { Cell::new(false) };
    static VISIBLE: Cell<bool> = const { Cell::new(false) };
    static RESET: Cell<bool> = const { Cell::new(false) };

}

#[derive(Component)]
struct View;

#[derive(Component)]
struct Sun;

#[derive(Component)]
struct Water;

#[derive(Component)]
struct Body {
    mesh: u32,
    material: u32,
    shadows: u8,
    version: u32,
}

#[derive(Resource, Default)]
struct SceneAssets {
    meshes: BTreeMap<u32, Handle<Mesh>>,
    materials: BTreeMap<u32, Handle<StandardMaterial>>,
    textures: BTreeMap<u32, Handle<Image>>,
    bodies: BTreeMap<u32, Entity>,
    version: u32,
}

#[wasm_bindgen]
pub fn start_scene(canvas: String) {
    let mode = UpdateMode::Continuous;
    let mut app = App::new();
    app.insert_resource(DirectionalLightShadowMap { size: 1024 });
    app.insert_resource(WinitSettings {
        focused_mode: mode,
        unfocused_mode: UpdateMode::reactive_low_power(Duration::from_millis(33)),
    })
    .insert_resource(ClearColor(Color::srgb(0.51, 0.69, 0.84)))
    .init_resource::<SceneAssets>()
    .add_plugins(DefaultPlugins.set(WindowPlugin {
        primary_window: Some(Window {
            canvas: Some(canvas),
            fit_canvas_to_parent: true,
            prevent_default_event_handling: false,
            ..default()
        }),
        ..default()
    }))
    .add_systems(Startup, mount)
    .add_systems(Update, (visibility, synchronize).chain());
    register_water(&mut app);
    app.sub_app_mut(RenderApp)
        .add_systems(Render, acknowledge_scene.after(RenderSystems::Render));
    app.run();
}

#[wasm_bindgen]
pub fn scene_geometry(id: u32, vertices: &[f32], indices: &[u32]) {
    UPLOADS.with(|uploads| {
        uploads.borrow_mut().meshes.insert(
            id,
            Geometry {
                vertices: vertices.to_vec(),
                indices: indices.to_vec(),
            },
        );
    });
}

#[wasm_bindgen]
pub fn scene_texture(id: u32, width: u32, height: u32, wrap_u: u32, wrap_v: u32, bytes: &[u8]) {
    UPLOADS.with(|uploads| {
        uploads.borrow_mut().textures.insert(
            id,
            Texture {
                width,
                height,
                wrap: [wrap_u, wrap_v],
                bytes: bytes.to_vec(),
            },
        );
    });
}

#[wasm_bindgen]
pub fn scene_material(id: u32, values: &[f32], texture: u32) {
    let Ok(values) = values.try_into() else {
        return;
    };
    UPLOADS.with(|uploads| {
        uploads
            .borrow_mut()
            .materials
            .insert(id, Appearance { values, texture });
    });
}

#[wasm_bindgen]
pub fn scene_frame(camera: &[f32], poses: &[f32]) {
    let Ok(camera) = camera.try_into() else {
        return;
    };
    FRAME.with(|frame| {
        *frame.borrow_mut() = Some(Frame {
            camera,
            poses: poses.to_vec(),
        });
    });
}

#[wasm_bindgen]
pub fn scene_ready() -> bool {
    READY.with(Cell::get)
}

#[wasm_bindgen]
pub fn show_scene(visible: bool) {
    VISIBLE.with(|flag| flag.set(visible));
}

#[wasm_bindgen]
pub fn reset_scene() {
    show_scene(false);
    RESET.with(|flag| flag.set(true));
    READY.with(|flag| flag.set(false));
    SCENE_UPDATED.with(|flag| flag.set(false));
    FRAME.with(|frame| frame.take());
    UPLOADS.with(|uploads| uploads.take());
}

fn mount(
    mut commands: Commands,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<OceanWaterMaterial>>,
) {
    commands.spawn((
        Camera3d::default(),
        Tonemapping::AcesFitted,
        View,
        Camera {
            is_active: false,
            ..default()
        },
    ));
    commands.spawn((
        DirectionalLight::default(),
        Sun,
        CascadeShadowConfigBuilder {
            num_cascades: 1,
            maximum_distance: 95.0,
            ..default()
        }
        .build(),
    ));
    commands.spawn((
        Water,
        NotShadowCaster,
        Mesh3d(meshes.add(Plane3d::new(Vec3::Z, Vec2::splat(2500.)))),
        MeshMaterial3d(materials.add(OceanWaterMaterial::new(Vec3::Z, 1.0, 0.45, true))),
        Visibility::Hidden,
    ));
    commands.insert_resource(GlobalAmbientLight {
        color: Color::srgb(0.82, 0.91, 1.0),
        brightness: 380.0,
        ..default()
    });
}

fn visibility(mut view: Single<&mut Camera, With<View>>) {
    view.is_active = VISIBLE.with(Cell::get);
}

fn clear_assets(commands: &mut Commands, state: &mut SceneAssets) {
    for entity in state.bodies.values() {
        commands.entity(*entity).despawn();
    }
    *state = SceneAssets::default();
}

fn synchronize(
    mut commands: Commands,
    mut state: ResMut<SceneAssets>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    mut images: ResMut<Assets<Image>>,
    mut globals: SceneView,
    mut bodies: Query<BodyComponents, (Without<View>, Without<Water>, Without<Sun>)>,
) {
    if RESET.with(|reset| reset.replace(false)) {
        clear_assets(&mut commands, &mut state);
    }
    let Some(frame) = FRAME.with(RefCell::take) else {
        return;
    };
    let uploads = UPLOADS.with(RefCell::take);
    apply_uploads(
        uploads,
        &mut state,
        &mut meshes,
        &mut materials,
        &mut images,
    );
    globals.set(frame.camera);
    update_bodies(&mut commands, &mut state, &mut bodies, &frame.poses);
    SCENE_UPDATED.with(|updated| updated.set(true));
}

fn acknowledge_scene(cache: Res<PipelineCache>) {
    let pending = cache.waiting_pipelines().count();
    if SCENE_UPDATED.with(Cell::get) && pending == 0 {
        READY.with(|ready| ready.set(true));
    }
}

#[derive(bevy::ecs::system::SystemParam)]
struct SceneView<'w, 's> {
    camera: Query<'w, 's, (&'static mut Transform, &'static mut Projection), With<View>>,
    sun: Query<
        'w,
        's,
        (&'static mut Transform, &'static mut DirectionalLight),
        (With<Sun>, Without<View>, Without<Water>),
    >,
    water: Query<
        'w,
        's,
        (
            &'static mut Transform,
            &'static mut Visibility,
            &'static MeshMaterial3d<OceanWaterMaterial>,
        ),
        (With<Water>, Without<View>, Without<Sun>),
    >,
    water_materials: ResMut<'w, Assets<OceanWaterMaterial>>,
    ambient: ResMut<'w, GlobalAmbientLight>,
    clear: ResMut<'w, ClearColor>,
}

impl SceneView<'_, '_> {
    fn set(&mut self, data: [f32; 24]) {
        if let Ok((mut view, mut projection)) = self.camera.single_mut() {
            *view = Transform::from_translation(Vec3::from_slice(&data[..3]))
                .with_rotation(Quat::from_slice(&data[3..7]).normalize());
            if let Projection::Perspective(settings) = &mut *projection {
                settings.fov = data[7];
                settings.near = data[8];
                settings.far = data[9];
            }
        }
        let direction = Vec3::from_slice(&data[10..13]);
        if let Ok((mut transform, mut light)) = self.sun.single_mut() {
            *transform = Transform::from_translation(direction).looking_at(Vec3::ZERO, Vec3::Y);
            light.illuminance = data[13] * 2800.0;
            light.color = Color::linear_rgb(data[14], data[15], data[16]);
            light.shadows_enabled = data[17] > 0.0;
        }
        if let Ok((mut transform, mut visibility, handle)) = self.water.single_mut() {
            *visibility = if data[22].is_finite() {
                Visibility::Visible
            } else {
                Visibility::Hidden
            };
            if data[22].is_finite() {
                transform.translation = Vec3::new(data[0], data[1], data[22]);
                let day = ((direction.z + 0.055) / 0.29).clamp(0.0, 1.0);
                let next = OceanWaterMaterial::new(direction, day, data[23], true);
                if self
                    .water_materials
                    .get(&handle.0)
                    .is_some_and(|water| *water != next)
                    && let Some(water) = self.water_materials.get_mut(&handle.0)
                {
                    *water = next;
                }
            }
        }
        self.ambient.brightness = data[18];
        self.clear.0 = Color::srgb(data[19], data[20], data[21]);
    }
}

fn apply_uploads(
    uploads: Uploads,
    state: &mut SceneAssets,
    meshes: &mut Assets<Mesh>,
    materials: &mut Assets<StandardMaterial>,
    images: &mut Assets<Image>,
) {
    for (id, texture) in uploads.textures {
        let mut image = Image::new(
            Extent3d {
                width: texture.width,
                height: texture.height,
                depth_or_array_layers: 1,
            },
            TextureDimension::D2,
            texture.bytes,
            TextureFormat::Rgba8UnormSrgb,
            RenderAssetUsages::default(),
        );
        let [address_mode_u, address_mode_v] = texture.wrap.map(address_mode);
        image.sampler = ImageSampler::Descriptor(ImageSamplerDescriptor {
            address_mode_u,
            address_mode_v,
            ..ImageSamplerDescriptor::linear()
        });
        if let Some(old) = state.textures.get(&id) {
            let _ = images.insert(old.id(), image);
        } else {
            state.textures.insert(id, images.add(image));
        }
    }
    for (id, mesh) in uploads.meshes {
        let mesh = create_mesh(mesh);
        if let Some(old) = state.meshes.get(&id) {
            let _ = meshes.insert(old.id(), mesh);
        } else {
            state.meshes.insert(id, meshes.add(mesh));
        }
    }
    for (id, appearance) in uploads.materials {
        let material = create_material(&appearance, state);
        if let Some(old) = state.materials.get(&id) {
            let _ = materials.insert(old.id(), material);
        } else {
            state.materials.insert(id, materials.add(material));
        }
    }
}

fn address_mode(mode: u32) -> ImageAddressMode {
    match mode {
        1 => ImageAddressMode::Repeat,
        2 => ImageAddressMode::MirrorRepeat,
        _ => ImageAddressMode::ClampToEdge,
    }
}

fn create_mesh(source: Geometry) -> Mesh {
    let mut positions = Vec::new();
    let mut normals = Vec::new();
    let mut uvs = Vec::new();
    let mut colors = Vec::new();
    for vertex in source.vertices.chunks_exact(12) {
        positions.push([vertex[0], vertex[1], vertex[2]]);
        normals.push([vertex[3], vertex[4], vertex[5]]);
        uvs.push([vertex[6], vertex[7]]);
        colors.push([vertex[8], vertex[9], vertex[10], vertex[11]]);
    }
    let mut mesh = Mesh::new(
        bevy::mesh::PrimitiveTopology::TriangleList,
        RenderAssetUsages::default(),
    )
    .with_inserted_attribute(Mesh::ATTRIBUTE_POSITION, positions)
    .with_inserted_attribute(Mesh::ATTRIBUTE_NORMAL, normals)
    .with_inserted_attribute(Mesh::ATTRIBUTE_UV_0, uvs)
    .with_inserted_attribute(Mesh::ATTRIBUTE_COLOR, colors);
    if !source.indices.is_empty() {
        mesh.insert_indices(Indices::U32(source.indices));
    }
    mesh
}

fn create_material(appearance: &Appearance, state: &SceneAssets) -> StandardMaterial {
    let [
        r,
        g,
        b,
        a,
        roughness,
        metallic,
        emission,
        alpha,
        blend,
        side,
        unlit,
    ] = appearance.values;
    StandardMaterial {
        base_color: Color::linear_rgba(r, g, b, a),
        base_color_texture: state.textures.get(&appearance.texture).cloned(),
        perceptual_roughness: roughness,
        metallic,
        emissive: LinearRgba::rgb(r * emission, g * emission, b * emission),
        alpha_mode: if blend > 0.0 {
            AlphaMode::Blend
        } else if alpha > 0.0 {
            AlphaMode::Mask(alpha)
        } else {
            AlphaMode::Opaque
        },
        cull_mode: if side == 0.0 {
            Some(Face::Back)
        } else if side == 1.0 {
            Some(Face::Front)
        } else {
            None
        },
        double_sided: side == 2.0,
        unlit: unlit > 0.0,
        ..default()
    }
}

type BodyComponents = (
    &'static mut Body,
    &'static mut Transform,
    &'static mut Mesh3d,
    &'static mut MeshMaterial3d<StandardMaterial>,
);

fn update_bodies(
    commands: &mut Commands,
    state: &mut SceneAssets,
    bodies: &mut Query<BodyComponents, (Without<View>, Without<Water>, Without<Sun>)>,
    rows: &[f32],
) {
    state.version = state.version.wrapping_add(1);
    let version = state.version;
    for row in rows.chunks_exact(14) {
        let (id, mesh, material) = (row[0] as u32, row[1] as u32, row[2] as u32);
        let (Some(mesh_asset), Some(material_asset)) =
            (state.meshes.get(&mesh), state.materials.get(&material))
        else {
            continue;
        };
        let transform = Transform::from_translation(Vec3::from_slice(&row[3..6]))
            .with_rotation(Quat::from_slice(&row[6..10]).normalize())
            .with_scale(Vec3::from_slice(&row[10..13]));
        let active = Body {
            mesh,
            material,
            shadows: row[13] as u8,
            version,
        };
        if let Some(entity) = state.bodies.get(&id)
            && let Ok((mut prior, mut pose, mut mesh_handle, mut material_handle)) =
                bodies.get_mut(*entity)
        {
            if prior.mesh != mesh {
                mesh_handle.0 = mesh_asset.clone();
            }
            if prior.material != material {
                material_handle.0 = material_asset.clone();
            }
            if prior.shadows != active.shadows {
                set_body_shadows(&mut commands.entity(*entity), active.shadows);
            }
            *prior = active;
            if *pose != transform {
                *pose = transform;
            }
        } else {
            let shadows = active.shadows;
            let mut entity = commands.spawn((
                active,
                transform,
                Mesh3d(mesh_asset.clone()),
                MeshMaterial3d(material_asset.clone()),
            ));
            set_body_shadows(&mut entity, shadows);
            state.bodies.insert(id, entity.id());
        }
    }
    state.bodies.retain(|_, entity| {
        let expired = bodies
            .get(*entity)
            .is_ok_and(|(body, ..)| body.version != version);
        if expired {
            commands.entity(*entity).despawn();
        }
        !expired
    });
}

fn set_body_shadows(entity: &mut EntityCommands<'_>, shadows: u8) {
    if shadows & 1 == 0 {
        entity.insert(NotShadowCaster);
    } else {
        entity.remove::<NotShadowCaster>();
    }
    if shadows & 2 == 0 {
        entity.insert(NotShadowReceiver);
    } else {
        entity.remove::<NotShadowReceiver>();
    }
}
