//! Native presentation of the Modelica rendering kernels. The live world and
//! camera stay in the same Bevy app when the presentation mode changes.
use bevy::{asset::uuid_handle, prelude::*, render::view::Tonemapping, shader::Shader};
use std::{io, str::FromStr};

mod geometry;
mod hierarchy;
mod raster;
pub use raster::{SceneryFade, scenery_gltf};
mod textures;
mod viewport;
pub use textures::TextureLayers;
pub use viewport::{MeshEdits, shared_layers};

/// Imported mesh roles are available for the first visibility pass of each tile.
#[derive(SystemSet, Clone, Debug, PartialEq, Eq, Hash)]
pub struct ScenerySync;

#[derive(Component)]
pub struct ParkedDetail(pub u8);

#[derive(SystemSet, Clone, Debug, PartialEq, Eq, Hash)]
pub struct MaterialSync;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Resource)]
pub enum RenderMode {
    #[default]
    Bevy,
    Raster,
    Ray,
}

impl FromStr for RenderMode {
    type Err = io::Error;

    fn from_str(value: &str) -> Result<Self, Self::Err> {
        match value {
            "bevy" => Ok(Self::Bevy),
            "modelica" | "raster" => Ok(Self::Raster),
            "raytrace" | "ray" => Ok(Self::Ray),
            _ => Err(io::Error::other(format!(
                "Unknown native renderer {value}. Choose bevy, raster or ray."
            ))),
        }
    }
}

#[derive(Resource, Clone, Copy, Default, PartialEq)]
pub struct WaterLevel(pub Option<f32>);

impl WaterLevel {
    fn medium(self) -> Vec4 {
        Vec4::new(self.0.unwrap_or(0.), f32::from(self.0.is_some()), 0., 0.)
    }
}

fn placed_sun(frame: &[Vec4; crate::earth::FRAME_ROWS]) -> Option<Vec3> {
    let sun = frame[1];
    (sun.w > 0.5).then(|| {
        if frame[5].x > 0.5 {
            Vec3::new(sun.x, sun.z, -sun.y)
        } else {
            sun.truncate()
        }
    })
}

#[derive(Component)]
pub struct SimulationCamera;

pub struct ModelicaRenderPlugin;

impl Plugin for ModelicaRenderPlugin {
    fn build(&self, app: &mut App) {
        app.init_resource::<RenderMode>()
            .init_resource::<WaterLevel>()
            .add_systems(
                PostUpdate,
                camera_view.before(bevy::camera::visibility::VisibilitySystems::CheckVisibility),
            );
        crate::earth::register_earth(app);
        crate::mipmaps::register(app);
        raster::install(app);
        viewport::install(app);
    }
}

fn camera_view(
    mut commands: Commands,
    mode: Res<RenderMode>,
    level: Res<WaterLevel>,
    mut cameras: Query<(Entity, &mut Tonemapping), With<SimulationCamera>>,
) {
    for (entity, mut tonemap) in &mut cameras {
        if mode.is_changed() || level.is_changed() || tonemap.is_added() {
            commands
                .entity(entity)
                .insert(viewport::camera_layers(*mode));
            *tonemap = if *mode == RenderMode::Bevy && level.0.is_none() {
                Tonemapping::AcesFitted
            } else {
                Tonemapping::Linear
            };
        }
    }
}

const RASTER: Handle<Shader> = uuid_handle!("2ac3dc33-b475-4dd3-aa86-bde8e7a57463");

fn shader(app: &mut App, handle: &Handle<Shader>, path: &str, source: &'static str) {
    app.world_mut()
        .resource_mut::<Assets<Shader>>()
        .insert(handle.id(), Shader::from_wesl(source, path))
        .expect("a UUID shader has a stable asset ID");
}
