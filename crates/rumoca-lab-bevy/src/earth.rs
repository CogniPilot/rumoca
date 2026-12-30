//! Bevy adapter for the Modelica Earth material used by both web GPU paths.
mod reflection;

use bevy::{
    asset::{RenderAssetUsages, uuid_handle},
    camera::visibility::{RenderLayers, VisibilityRange},
    core_pipeline::prepass::{DepthPrepass, NormalPrepass},
    image::{ImageAddressMode, ImageSampler, ImageSamplerDescriptor},
    light::{NotShadowCaster, NotShadowReceiver},
    mesh::MeshVertexBufferLayoutRef,
    pbr::{MaterialPipeline, MaterialPipelineKey},
    prelude::*,
    render::render_resource::{
        AsBindGroup, CompareFunction, Extent3d, Face, RenderPipelineDescriptor,
        SpecializedMeshPipelineError, TextureDimension, TextureFormat,
    },
    shader::{Shader, ShaderRef},
};

#[allow(dead_code, non_snake_case)]
mod beam {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab-bevy/src/beam_sample.rs"
    ));
}

const SHADER: Handle<Shader> = uuid_handle!("0124da63-b338-43b4-87f0-7ba966673bf4");

/// All variants use the same root, independent of their differing canopy bounds.
pub fn tree_visibility(near: bool) -> VisibilityRange {
    let fade = rumoca_lab::earth::tree_fade();
    let (start_margin, end_margin) = if near {
        (0.0..0.0, fade)
    } else {
        (fade, f32::MAX..f32::MAX)
    };
    VisibilityRange {
        start_margin,
        end_margin,
        use_aabb: false,
    }
}

#[derive(Component)]
struct CrossfadeNormals;

// Bevy 0.20 applies visibility dithering in pbr_prepass only with a fragment
// target. Depth-only draws leave discarded branches in front of the background.
fn crossfade_prepass(
    mut commands: Commands,
    ranges: Query<&VisibilityRange>,
    views: Query<
        (
            Entity,
            Option<&RenderLayers>,
            Has<NormalPrepass>,
            Has<CrossfadeNormals>,
        ),
        With<DepthPrepass>,
    >,
) {
    let fading = ranges.iter().any(|range| !range.is_abrupt());
    for (entity, layers, normals, owned) in &views {
        let needed = fading
            && layers
                .unwrap_or_default()
                .intersects(&RenderLayers::default());
        if needed && !normals {
            commands
                .entity(entity)
                .insert((NormalPrepass, CrossfadeNormals));
        } else if !needed && owned {
            commands
                .entity(entity)
                .remove::<(NormalPrepass, CrossfadeNormals)>();
        }
    }
}

// Keep the shorter layouts for frames without extra lamps or precipitation shelters.
pub(crate) const BASE_ROWS: usize = 64;
pub const FLEET_ROWS: usize = BASE_ROWS + 14 * 6;
pub const BODY_BEAMS: usize = 4;
const EXTRA_BEAMS: usize = 2;
const BEAM_ROWS: usize = 3;
const LAMP_ROWS: usize = FLEET_ROWS + EXTRA_BEAMS * BEAM_ROWS;
const SHELTERS: usize = 16;
pub(crate) const FRAME_ROWS: usize = LAMP_ROWS + SHELTERS * 2;

fn beam_offset(slot: usize) -> usize {
    if slot < BODY_BEAMS {
        18 + slot * BEAM_ROWS
    } else {
        FLEET_ROWS + (slot - BODY_BEAMS) * BEAM_ROWS
    }
}

#[derive(Asset, TypePath, AsBindGroup, Clone)]
pub(crate) struct EarthMaterial {
    #[uniform(0)]
    pub(crate) frame: [Vec4; FRAME_ROWS],
    #[texture(1, dimension = "3d")]
    #[sampler(2)]
    pub(crate) field: Handle<Image>,
    #[texture(3)]
    #[sampler(4)]
    pub(crate) atlas: Handle<Image>,
    #[texture(5, sample_type = "u_int")]
    pub(crate) catalog: Handle<Image>,
    #[texture(6, sample_type = "u_int")]
    pub(crate) lamps: Handle<Image>,
    #[uniform(7)]
    reflection_pass: u32,
}

impl EarthMaterial {
    pub(crate) fn empty(images: &mut Assets<Image>) -> Self {
        Self {
            reflection_pass: 0,
            frame: [Vec4::ZERO; FRAME_ROWS],
            field: images.add(image([2, 2, 2], TextureFormat::R8Unorm, vec![0; 8])),
            atlas: images.add(image([1, 1, 1], TextureFormat::Rgba8Unorm, vec![0; 4])),
            lamps: images.add(image([1, 1, 1], TextureFormat::Rgba32Uint, vec![0; 16])),
            catalog: images.add(image([1, 1, 1], TextureFormat::Rgba32Uint, vec![0; 16])),
        }
    }
}

impl Material for EarthMaterial {
    fn fragment_shader() -> ShaderRef {
        SHADER.clone().into()
    }

    fn alpha_mode(&self) -> AlphaMode {
        AlphaMode::Blend
    }

    fn depth_bias(&self) -> f32 {
        -100_000.
    }

    fn enable_prepass() -> bool {
        false
    }

    fn enable_shadows() -> bool {
        false
    }

    fn specialize(
        _: &MaterialPipeline,
        descriptor: &mut RenderPipelineDescriptor,
        _: &MeshVertexBufferLayoutRef,
        _: MaterialPipelineKey<Self>,
    ) -> Result<(), SpecializedMeshPipelineError> {
        descriptor.primitive.cull_mode = Some(Face::Front);
        if let Some(state) = &mut descriptor.depth_stencil {
            state.depth_compare = Some(CompareFunction::Always);
            state.depth_write_enabled = Some(false);
        }
        Ok(())
    }
}

#[derive(Resource)]
pub struct EarthView {
    pub frame: [Vec4; FRAME_ROWS],
    pub season: Vec4,
    pub catalog: Option<Image>,
    pub lamps: Option<Image>,
    pub atlas: Option<Image>,
    pub field: Option<Image>,
}

impl Default for EarthView {
    fn default() -> Self {
        Self {
            frame: [Vec4::ZERO; FRAME_ROWS],
            season: Vec4::ZERO,
            catalog: None,
            lamps: None,
            atlas: None,
            field: None,
        }
    }
}

fn image(size: [u32; 3], format: TextureFormat, data: Vec<u8>) -> Image {
    let [width, height, depth_or_array_layers] = size;
    let volume = depth_or_array_layers > 1;
    let mut image = Image::new(
        Extent3d {
            width,
            height,
            depth_or_array_layers,
        },
        if volume {
            TextureDimension::D3
        } else {
            TextureDimension::D2
        },
        data,
        format,
        RenderAssetUsages::default(),
    );
    let wrap = if volume {
        ImageAddressMode::Repeat
    } else {
        ImageAddressMode::ClampToEdge
    };
    image.sampler = ImageSampler::Descriptor(ImageSamplerDescriptor {
        address_mode_u: ImageAddressMode::Repeat,
        address_mode_v: wrap,
        address_mode_w: wrap,
        ..ImageSamplerDescriptor::linear()
    });
    image
}

impl EarthView {
    pub fn set_shelters(&mut self, nearby: impl Iterator<Item = (bool, [f32; 8])>) {
        let mut count = 0;
        for (inside, volume) in nearby {
            if count == SHELTERS && !inside {
                continue;
            }
            // Preserve the occupied room even in unusually dense neighbourhoods.
            let start = LAMP_ROWS + 2 * count.min(SHELTERS - 1);
            self.frame[start] = Vec4::from_slice(&volume[..4]);
            self.frame[start + 1] = Vec4::from_slice(&volume[4..]);
            count = (count + 1).min(SHELTERS);
        }
        self.frame[8].w = count as f32;
    }

    pub fn push_beam(&mut self, position: Vec4, axis: Vec4, tint: Vec4) {
        let slot = self.frame[7].z as usize;
        if slot >= BODY_BEAMS + EXTRA_BEAMS {
            return;
        }
        let start = beam_offset(slot);
        self.frame[start..start + BEAM_ROWS].copy_from_slice(&[position, axis, tint]);
        self.frame[7].z = (slot + 1) as f32;
    }

    #[cfg(any(target_arch = "wasm32", test))]
    pub(crate) fn receive_frame(&mut self, data: &[f32]) {
        let rows = data.len() / 4;
        if data.len() != rows * 4
            || !matches!(rows, BASE_ROWS | FLEET_ROWS | LAMP_ROWS | FRAME_ROWS)
        {
            return;
        }
        for (target, values) in self.frame.iter_mut().zip(data.chunks_exact(4)) {
            *target = Vec4::from_slice(values);
        }
        self.frame[8].w = if rows == FRAME_ROWS {
            self.frame[8].w.clamp(0., SHELTERS as f32)
        } else {
            0.
        };
        let extra = if rows >= LAMP_ROWS { EXTRA_BEAMS } else { 0 };
        self.frame[7].z = self.frame[7].z.clamp(0., (BODY_BEAMS + extra) as f32);
        self.frame[7].w = self.frame[7]
            .w
            .clamp(0., if rows == BASE_ROWS { 5. } else { 19. });
    }

    pub fn set_lamps(&mut self, pixels: impl Into<Vec<u8>>) {
        let pixels = pixels.into();
        if !pixels.is_empty() && pixels.len().is_multiple_of(8192) {
            self.lamps = Some(image(
                [512, (pixels.len() / 8192) as u32, 1],
                TextureFormat::Rgba32Uint,
                pixels,
            ));
        }
    }

    pub fn set_catalog(&mut self, cols: u32, rows: u32, records: &[u8]) {
        if cols > 0 && rows > 0 && records.len() as u64 == u64::from(cols) * u64::from(rows) * 16 {
            self.catalog = Some(image(
                [cols, rows, 1],
                TextureFormat::Rgba32Uint,
                records.to_vec(),
            ));
        }
    }

    pub fn set_atlas(&mut self, colors: &[u8]) {
        if colors.len() == 192 * 96 * 4 {
            self.atlas = Some(image(
                [192, 96, 1],
                TextureFormat::Rgba8Unorm,
                colors.to_vec(),
            ));
        }
    }

    pub fn set_field(&mut self, density: &[u8]) {
        if density.len() == 64 * 64 * 64 {
            self.field = Some(image(
                [64, 64, 64],
                TextureFormat::R8Unorm,
                density.to_vec(),
            ));
        }
    }
}

#[derive(Component)]
struct BeamIndex(usize);

fn prepare_beams(mut commands: Commands) {
    for i in 0..BODY_BEAMS + EXTRA_BEAMS {
        commands.spawn((BeamIndex(i), SpotLight::default(), Visibility::Hidden));
        commands.spawn((BeamIndex(i), PointLight::default(), Visibility::Hidden));
    }
}

// Calibrate the Modelica key and fill for Bevy's default camera exposure.
const LUX_PER_UNIT: f32 = 1550.0;

pub fn key_lux(key: f32) -> f32 {
    LUX_PER_UNIT * key
}

pub fn ambient_brightness(fill: f32) -> f32 {
    16.0 + 850.0 * fill
}

// Bevy divides the luminous flux of a local light by 4π.
const CANDELA_TO_LUMENS: f32 = 4.0 * std::f32::consts::PI * LUX_PER_UNIT;

// A fixed-intensity PBR light cannot apply a shoulder per fragment. Match
// BeamSample on axis at one fifth of its useful range, then let Bevy apply
// inverse-square falloff and the receiver's own orientation and material.
fn exposed_lumens(power: f32, reach: f32, sun_up: f32) -> Option<f32> {
    let mut p = beam::DEFAULT_P;
    let range = (reach * 0.2).max(0.2);
    for (key, value) in [
        ("range_m", range),
        ("reach_m", reach),
        ("incidence", 1.),
        ("axisCos", 1.),
        ("coneCos", 0.),
        ("innerCos", 1.),
        ("sunUp", sun_up),
        ("red", power),
        ("green", power),
        ("blue", power),
    ] {
        p[beam::p_slot(key)?] = f64::from(value);
    }
    let mut y = [0.; beam::Y_LEN];
    beam::refresh_algebraics(0., &mut y, &p).ok()?;
    let diffuse = y[beam::y_slot("lampRed")?] as f32;
    Some(CANDELA_TO_LUMENS * diffuse * std::f32::consts::PI * range * range)
}

type BeamSlot<'a> = (
    &'a BeamIndex,
    &'a mut Transform,
    Option<&'a mut SpotLight>,
    Option<&'a mut PointLight>,
    &'a mut Visibility,
);

fn project_beams(view: Res<EarthView>, mut beams: Query<BeamSlot>) {
    if !view.is_changed() {
        return;
    }
    let count = if view.frame[1].w > 0. {
        view.frame[7].z as usize
    } else {
        0
    };
    for (slot, mut pose, spot, point, mut visibility) in &mut beams {
        let k = beam_offset(slot.0);
        let [position, axis, tint] = [view.frame[k], view.frame[k + 1], view.frame[k + 2]];
        // Bevy spotlights cover less than a hemisphere. Approximate broader
        // emitters with a point light while retaining their radiance and range.
        if slot.0 >= count || point.is_some() != (axis.w <= f32::EPSILON) {
            *visibility = Visibility::Hidden;
            continue;
        }
        let power = tint.truncate().max_element().max(f32::EPSILON);
        let rgb = tint.truncate() / power;
        let intensity = exposed_lumens(power, position.w, view.frame[1].z).unwrap_or_default();
        let color = Color::linear_rgb(rgb.x, rgb.y, rgb.z);
        pose.translation = position.truncate();
        if let Some(mut light) = spot {
            light.intensity = intensity;
            light.color = color;
            light.range = position.w;
            light.outer_angle = axis.w.min(1.).acos();
            light.inner_angle = tint.w.clamp(axis.w.min(1.), 1.).acos();
            pose.look_to(axis.truncate(), Vec3::Y);
        } else if let Some(mut light) = point {
            light.intensity = intensity;
            light.color = color;
            light.range = position.w;
        }
        *visibility = Visibility::Visible;
    }
}

#[derive(Component)]
pub(crate) struct Sky;

fn prepare(
    mut commands: Commands,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<EarthMaterial>>,
    mut images: ResMut<Assets<Image>>,
) {
    let material = EarthMaterial::empty(&mut images);
    let cube = meshes.add(Cuboid::from_size(Vec3::splat(64.)));
    reflection::mount(
        &mut commands,
        &mut images,
        &mut materials,
        &material,
        cube.clone(),
    );
    commands.spawn((
        Sky,
        Mesh3d(cube),
        MeshMaterial3d(materials.add(material)),
        NotShadowCaster,
        NotShadowReceiver,
        Visibility::Hidden,
    ));
}

fn update(
    mut scene: ResMut<EarthView>,
    mut materials: ResMut<Assets<EarthMaterial>>,
    mut images: ResMut<Assets<Image>>,
    sky: Single<
        (
            &MeshMaterial3d<EarthMaterial>,
            &mut Transform,
            &mut Visibility,
        ),
        With<Sky>,
    >,
) {
    if !scene.is_changed() {
        return;
    }
    let (id, mut transform, mut visibility) = sky.into_inner();
    *visibility = if scene.frame[1].w > 0. {
        Visibility::Visible
    } else {
        Visibility::Hidden
    };
    transform.translation = scene.frame[0].truncate();
    let Some(mut material) = materials.get_mut(&id.0) else {
        return;
    };
    material.frame = scene.frame;
    if let Some(texture) = scene.lamps.take()
        && let Some(mut old) = images.get_mut(&material.lamps)
    {
        *old = texture;
    }
    if let Some(texture) = scene.catalog.take() {
        material.catalog = images.add(texture);
    }
    if let Some(texture) = scene.atlas.take() {
        material.atlas = images.add(texture);
    }
    if let Some(texture) = scene.field.take() {
        material.field = images.add(texture);
    }
}

pub fn register_earth(app: &mut App) {
    reflection::register(app);
    let shader = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/earth.wesl"
    ));
    let shader = Shader::from_wesl(shader, "embedded://rumoca_lab_bevy/earth.wesl");
    app.world_mut()
        .resource_mut::<Assets<Shader>>()
        .insert(&SHADER, shader)
        .expect("embedded shader handle");
    app.init_resource::<EarthView>()
        .add_plugins(MaterialPlugin::<EarthMaterial>::default())
        .add_systems(Startup, (prepare, prepare_beams))
        .add_systems(Last, crossfade_prepass)
        .add_systems(
            PostUpdate,
            (update, project_beams).before(TransformSystems::Propagate),
        );
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn crossfading_trees_need_matching_depth_coverage_only_in_scene_views() {
        let mut app = App::new();
        app.add_systems(Last, crossfade_prepass);
        let view = app.world_mut().spawn(DepthPrepass).id();
        let reflection = app
            .world_mut()
            .spawn((DepthPrepass, RenderLayers::layer(30)))
            .id();
        let existing = app.world_mut().spawn((DepthPrepass, NormalPrepass)).id();
        app.world_mut().spawn(VisibilityRange::abrupt(0., 100.));
        app.update();
        assert!(app.world().get::<NormalPrepass>(view).is_none());
        let crown = app.world_mut().spawn(tree_visibility(true)).id();
        let proxy = app.world_mut().spawn(tree_visibility(false)).id();
        app.update();
        assert!(app.world().get::<NormalPrepass>(view).is_some());
        assert!(app.world().get::<NormalPrepass>(reflection).is_none());
        app.world_mut().despawn(crown);
        app.world_mut().despawn(proxy);
        app.update();
        assert!(app.world().get::<NormalPrepass>(view).is_none());
        assert!(app.world().get::<NormalPrepass>(existing).is_some());
    }

    fn active(app: &mut App) -> Vec<(bool, f32)> {
        let world = app.world_mut();
        let mut lights = world.query::<BeamSlot>();
        lights
            .iter(world)
            .filter(|(.., visibility)| **visibility == Visibility::Visible)
            .map(|(_, _, spot, point, _)| {
                if let Some(light) = spot {
                    assert!(light.inner_angle < light.outer_angle);
                    assert!(light.outer_angle < std::f32::consts::FRAC_PI_2);
                    (true, light.range)
                } else {
                    (false, point.unwrap().range)
                }
            })
            .collect()
    }

    #[test]
    fn daylight_attenuates_both_exhaust_and_landing_lamps() {
        for (power, reach) in [(84., 10.), (124000., 260.)] {
            let day = exposed_lumens(power, reach, 0.8).unwrap();
            let night = exposed_lumens(power, reach, -0.8).unwrap();
            assert!(day > 0. && day < 0.1 * night);
            assert!(night < CANDELA_TO_LUMENS * power);
        }
    }

    #[test]
    fn occupied_shelter_survives_nearby_capacity_and_clears_on_exit() {
        let mut view = EarthView::default();
        let room = [10., 20., 190., 0., 1., 8., 4., 3.];
        let others = std::iter::repeat_n((false, [0.; 8]), SHELTERS);
        view.set_shelters(others.chain([(true, room)]));
        assert_eq!(view.frame[8].w, SHELTERS as f32);
        assert_eq!(view.frame[FRAME_ROWS - 2], Vec4::from_slice(&room[..4]));
        assert_eq!(view.frame[FRAME_ROWS - 1], Vec4::from_slice(&room[4..]));
        view.set_shelters(std::iter::empty());
        assert_eq!(view.frame[8].w, 0.);
    }

    #[test]
    fn extended_frames_preserve_shorter_earth_layouts() {
        let mut data = [0.; FRAME_ROWS * 4];
        data[7] = 1.;
        data[30] = 6.;
        data[31] = 19.;
        data[35] = 1.;
        let mut view = EarthView::default();
        for slot in 0..6 {
            let i = beam_offset(slot) * 4;
            data[i + 3] = 10. + slot as f32;
            data[i + 4] = 1.;
            data[i + 7] = if slot == 5 { -1. } else { 0.96 };
            data[i + 8] = 1.;
            data[i + 11] = 0.99;
        }
        view.receive_frame(&data);
        assert_eq!(view.frame[8].w, 1.);
        let mut app = App::new();
        app.add_systems(Startup, prepare_beams)
            .add_systems(Update, project_beams)
            .insert_resource(view);
        app.update();
        let lit = active(&mut app);
        assert_eq!(lit.len(), 6);
        assert!(lit.contains(&(true, 14.)) && lit.contains(&(false, 15.)));
        for (size, volumes) in [(LAMP_ROWS, 19.), (FLEET_ROWS, 19.), (BASE_ROWS, 5.)] {
            app.world_mut()
                .resource_mut::<EarthView>()
                .receive_frame(&data[..size * 4]);
            app.update();
            assert_eq!(
                active(&mut app).len(),
                if size == LAMP_ROWS { 6 } else { BODY_BEAMS }
            );
            assert_eq!(app.world().resource::<EarthView>().frame[8].w, 0.);
            assert_eq!(app.world().resource::<EarthView>().frame[7].w, volumes);
        }
    }

    #[test]
    fn broad_and_focused_beams_reuse_slots_without_leaving_lights_on() {
        let mut app = App::new();
        app.add_systems(Startup, prepare_beams)
            .add_systems(Update, project_beams);
        let mut view = EarthView::default();
        view.frame[1].w = 1.;
        view.frame[7].z = 1.;
        view.frame[18] = Vec4::W * 100.;
        view.frame[19] = Vec3::X.extend(0.96);
        view.frame[20] = Vec3::ONE.extend(0.99);
        app.insert_resource(view);
        app.update();
        assert_eq!(active(&mut app), [(true, 100.)]);
        let frame = &mut app.world_mut().resource_mut::<EarthView>().frame;
        frame[18].w = 10.;
        frame[19].w = -0.99;
        frame[20].w = -0.94;
        app.update();
        assert_eq!(active(&mut app), [(false, 10.)]);
        app.world_mut().resource_mut::<EarthView>().frame[7].z = 0.;
        app.update();
        assert!(active(&mut app).is_empty());
    }
}
