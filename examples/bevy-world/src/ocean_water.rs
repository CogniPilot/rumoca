use bevy::{
    asset::{load_internal_asset, uuid_handle},
    prelude::*,
    render::render_resource::AsBindGroup,
    shader::{Shader, ShaderRef},
};

#[derive(Asset, TypePath, AsBindGroup, Clone, PartialEq)]
pub(crate) struct OceanWaterMaterial {
    #[uniform(0)]
    sun: Vec4,
    #[uniform(0)]
    conditions: Vec4,
}

const WATER_SHADER: Handle<Shader> = uuid_handle!("e61ca815-6d78-4ef8-b8cc-c1898908f93e");

impl OceanWaterMaterial {
    pub(crate) fn new(sun: Vec3, day: f32, swell: f32, z_up: bool) -> Self {
        Self {
            sun: sun.extend(0.0),
            conditions: Vec4::new(day, swell, u8::from(z_up) as f32, 0.0),
        }
    }
}

impl Material for OceanWaterMaterial {
    fn fragment_shader() -> ShaderRef {
        WATER_SHADER.clone().into()
    }

    fn alpha_mode(&self) -> AlphaMode {
        AlphaMode::Blend
    }
}

pub(crate) fn register_water(app: &mut App) {
    load_internal_asset!(app, WATER_SHADER, "ocean_water.wgsl", Shader::from_wgsl);
    app.add_plugins(MaterialPlugin::<OceanWaterMaterial>::default());
}
