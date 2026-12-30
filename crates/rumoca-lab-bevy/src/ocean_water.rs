use bevy::{
    asset::uuid_handle,
    mesh::MeshVertexBufferLayoutRef,
    pbr::{MaterialPipeline, MaterialPipelineKey},
    prelude::*,
    render::render_resource::{
        AsBindGroup, RenderPipelineDescriptor, SpecializedMeshPipelineError,
    },
    shader::{Shader, ShaderRef},
};

#[cfg(target_arch = "wasm32")]
pub(crate) mod browser;

const DROPS: usize = 4 * 96;

#[derive(Component, Clone, Copy)]
pub enum Water {
    Surface,
    Spray,
}

impl Water {
    pub fn layers(surface: OceanWaterMaterial) -> [(Self, Mesh, OceanWaterMaterial); 2] {
        [
            (Self::Surface, surface_mesh(), surface.clone()),
            (Self::Spray, spray_mesh(), surface.as_spray()),
        ]
    }

    /// The residual trail belongs to the surface, even after both bows lift.
    pub fn visible(self, surface: Option<&rumoca_lab::water::Surface>) -> bool {
        matches!(self, Self::Surface)
            || surface
                .and_then(|s| s.release.as_ref())
                .is_some_and(|r| r.motion[3] > 0.)
    }
}

#[derive(Asset, TypePath, AsBindGroup, Clone, PartialEq)]
pub struct OceanWaterMaterial {
    #[uniform(0)]
    sun: Vec4,
    #[uniform(0)]
    conditions: Vec4,
    #[uniform(0)]
    tide: Vec4,
    #[uniform(0)]
    swell: Vec4,
    #[uniform(0)]
    grid: [Vec4; 256],
    #[uniform(0)]
    basis: Vec4,
    #[uniform(0)]
    motion: Vec4,
    #[uniform(0)]
    stems: [Vec4; 2],
    #[uniform(0)]
    sterns: [Vec4; 2],
    #[uniform(0)]
    jets: [Vec4; 8],
    #[uniform(0)]
    tracks: [Vec4; 48],
    #[texture(1)]
    #[sampler(2)]
    pub(crate) sky: Option<Handle<Image>>,
    #[uniform(3)]
    flow: Vec4,
}

const WATER_SHADER: Handle<Shader> = uuid_handle!("e61ca815-6d78-4ef8-b8cc-c1898908f93e");

impl OceanWaterMaterial {
    pub fn new(sun: Vec3, day: f32, swell: f32, z_up: bool) -> Self {
        Self::frame(sun, day, Vec2::X * (swell / 0.09), z_up, -1.)
    }

    pub fn as_spray(mut self) -> Self {
        self.tide.w = 1.;
        self
    }

    pub fn set_weather(&mut self, wind_enu: Vec2, seconds: f32) {
        self.conditions.x = wind_enu.x;
        self.conditions.y = wind_enu.y;
        self.conditions.w = seconds;
    }

    pub fn set_surface(&mut self, frame: Option<&rumoca_lab::water::Surface>) {
        if self.flow != Vec4::ZERO {
            // Keep the surveyed elevations and shoreline instead of attaching
            // the open-water grid and the active boat's wake.
            return;
        }
        self.basis = Vec4::ZERO;
        self.motion = Vec4::ZERO;
        let Some(surface) = frame else {
            self.tide.y = 0.;
            return;
        };
        self.tide.x = surface.tide;
        self.tide.y = rumoca_lab::water::SPACING;
        if let Some(wake) = &surface.release {
            self.basis = Vec4::from_array(wake.basis);
            self.motion = Vec4::from_array(wake.motion);
            self.stems = wake.bow.map(Vec4::from_array);
            self.sterns = wake.stern.map(Vec4::from_array);
            self.tracks = std::array::from_fn(|i| Vec4::from_array(wake.tracks.as_flattened()[i]));
            for (jet, row) in self.jets.chunks_exact_mut(2).zip(wake.jets) {
                jet[0] = Vec3::from_slice(&row).extend(0.);
                jet[1] = Vec3::from_slice(&row[3..]).extend(0.);
            }
        }
        self.swell = Vec4::from_array(surface.swell);
        for (cell, row) in self.grid.iter_mut().zip(surface.tile.chunks_exact(4)) {
            *cell = Vec4::from_slice(row);
        }
    }

    pub fn set_sun(&mut self, sun: Vec3, day: f32) {
        self.sun = sun.extend(day);
    }

    pub(crate) fn bind_sky(&mut self, sky: Option<Handle<Image>>) {
        self.tide.z = f32::from(sky.is_some());
        self.sky = sky;
    }

    fn frame(sun: Vec3, day: f32, wind_enu: Vec2, z_up: bool, seconds: f32) -> Self {
        Self {
            sky: None,
            flow: Vec4::ZERO,
            sun: sun.extend(day),
            tide: Vec4::ZERO,
            swell: Vec4::ZERO,
            grid: [Vec4::ZERO; 256],
            basis: Vec4::ZERO,
            motion: Vec4::ZERO,
            stems: [Vec4::ZERO; 2],
            sterns: [Vec4::ZERO; 2],
            jets: [Vec4::ZERO; 8],
            tracks: [Vec4::ZERO; 48],
            conditions: Vec4::new(wind_enu.x, wind_enu.y, u8::from(z_up) as f32, seconds),
        }
    }
}

impl Material for OceanWaterMaterial {
    fn vertex_shader() -> ShaderRef {
        WATER_SHADER.clone().into()
    }

    fn fragment_shader() -> ShaderRef {
        WATER_SHADER.clone().into()
    }

    fn specialize(
        _: &MaterialPipeline,
        descriptor: &mut RenderPipelineDescriptor,
        _: &MeshVertexBufferLayoutRef,
        _: MaterialPipelineKey<Self>,
    ) -> Result<(), SpecializedMeshPipelineError> {
        descriptor.primitive.cull_mode = None;
        Ok(())
    }

    fn alpha_mode(&self) -> AlphaMode {
        AlphaMode::Blend
    }

    fn depth_bias(&self) -> f32 {
        // Bevy sorts transparent draws by the mesh centre. Spray encodes a
        // particle ID in local Z, so sort it after the sea from either side.
        if self.tide.w > 0. { DROPS as f32 } else { 0. }
    }
}

/// The generated WaterGrid maps the 6 km XZ plane into a camera-centred patch.
pub fn surface_mesh() -> Mesh {
    Plane3d::default()
        .mesh()
        .size(6000., 6000.)
        .subdivisions(191)
        .build()
}

pub fn spray_mesh() -> Mesh {
    use bevy::{asset::RenderAssetUsages, mesh::PrimitiveTopology};
    let corners = [
        [-1., -1.],
        [1., -1.],
        [1., 1.],
        [-1., -1.],
        [1., 1.],
        [-1., 1.],
    ];
    let points = (0..DROPS)
        .flat_map(|i| corners.map(|[x, y]| [x, y, i as f32]))
        .collect::<Vec<_>>();
    Mesh::new(
        PrimitiveTopology::TriangleList,
        RenderAssetUsages::RENDER_WORLD,
    )
    .with_inserted_attribute(Mesh::ATTRIBUTE_POSITION, points)
}

#[cfg(all(feature = "desktop", not(target_arch = "wasm32")))]
fn bind_channels(
    mut commands: Commands,
    imported: Query<
        (Entity, &bevy::gltf::GltfMaterialExtras),
        Added<bevy::gltf::GltfMaterialExtras>,
    >,
    mut materials: ResMut<Assets<OceanWaterMaterial>>,
) {
    #[derive(serde::Deserialize)]
    struct Channel {
        #[serde(rename = "waterFlow")]
        flow: [f32; 4],
    }
    for (entity, extras) in &imported {
        let Ok(Channel { flow }) = serde_json::from_str(&extras.value) else {
            continue;
        };
        let mut material = OceanWaterMaterial::new(Vec3::Y, 1., 0., false);
        material.flow = Vec4::from_array(flow);
        commands
            .entity(entity)
            .remove::<MeshMaterial3d<StandardMaterial>>()
            .insert((
                Water::Surface,
                crate::renderer::shared_layers(),
                bevy::light::NotShadowCaster,
                MeshMaterial3d(materials.add(material)),
            ));
    }
}

pub fn register_water(app: &mut App) {
    let source = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/ocean_water.wesl"
    ));
    let shader = Shader::from_wesl(source, "embedded://rumoca_lab_bevy/ocean_water.wesl");
    app.world_mut()
        .resource_mut::<Assets<Shader>>()
        .insert(&WATER_SHADER, shader)
        .expect("embedded water shader handle");
    app.add_plugins(MaterialPlugin::<OceanWaterMaterial>::default());
    #[cfg(all(feature = "desktop", not(target_arch = "wasm32")))]
    app.add_systems(
        PostUpdate,
        bind_channels.before(crate::renderer::MaterialSync),
    );
}
