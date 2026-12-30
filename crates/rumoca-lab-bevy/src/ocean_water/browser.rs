use super::OceanWaterMaterial;
pub(crate) use super::Water;
use bevy::{light::NotShadowCaster, prelude::*};
use wasm_bindgen::prelude::*;

/// The direct world worker has named FMI observations instead of a packed
/// placement frame. Both web hosts use the same grid and release history.
#[wasm_bindgen]
#[derive(Default)]
pub struct WaterSampler(rumoca_lab::water::Sampler);

#[wasm_bindgen]
pub struct WaterSample(pub(crate) rumoca_lab::water::Surface);

#[wasm_bindgen]
impl WaterSampler {
    #[wasm_bindgen(constructor)]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn observe(
        &mut self,
        time: f64,
        east: f64,
        north: f64,
        fields: &[f64],
        tile: &[f64],
        single_bow: bool,
    ) -> Result<WaterSample, JsError> {
        self.0
            .read_fields(time, [east, north, 0.], fields, tile, single_bow)
            .map(WaterSample)
            .map_err(|message| JsError::new(&message))
    }
}

pub(crate) fn mount_water(
    commands: &mut Commands,
    meshes: &mut Assets<Mesh>,
    materials: &mut Assets<OceanWaterMaterial>,
    z_up: bool,
) {
    let rotation = if z_up {
        Quat::from_rotation_x(std::f32::consts::FRAC_PI_2)
    } else {
        Quat::IDENTITY
    };
    let surface = OceanWaterMaterial::new(Vec3::Z, 1., 0.45, z_up);
    for (kind, mesh, material) in Water::layers(surface) {
        commands.spawn((
            kind,
            NotShadowCaster,
            bevy::camera::visibility::NoFrustumCulling,
            Mesh3d(meshes.add(mesh)),
            MeshMaterial3d(materials.add(material)),
            Transform::from_rotation(rotation),
            Visibility::Hidden,
        ));
    }
}

#[derive(bevy::ecs::system::SystemParam)]
pub(crate) struct WaterView<'w, 's> {
    water: Query<
        'w,
        's,
        (
            &'static Water,
            &'static mut Transform,
            &'static mut Visibility,
            &'static MeshMaterial3d<OceanWaterMaterial>,
        ),
    >,
    water_materials: ResMut<'w, Assets<OceanWaterMaterial>>,
}

impl WaterView<'_, '_> {
    pub(crate) fn set(
        &mut self,
        center: Vec3,
        mut next: OceanWaterMaterial,
        surface: Option<&rumoca_lab::water::Surface>,
        wind: Vec2,
        seconds: f32,
    ) {
        if surface.is_some() {
            next.set_weather(wind, seconds);
            next.set_surface(surface);
        }
        for (kind, mut transform, mut visibility, handle) in &mut self.water {
            if !center.is_finite() || !kind.visible(surface) {
                *visibility = Visibility::Hidden;
                continue;
            }
            *visibility = Visibility::Visible;
            transform.translation = center;
            let mut layer = if matches!(kind, Water::Spray) {
                next.clone().as_spray()
            } else {
                next.clone()
            };
            let current = self.water_materials.get(&handle.0);
            layer.bind_sky(current.and_then(|material| material.sky.clone()));
            if current != Some(&layer)
                && let Some(mut water) = self.water_materials.get_mut(&handle.0)
            {
                *water = layer;
            }
        }
    }
}
