//! Native presentation of the Modelica rendering kernels. The live world and
//! camera stay in the same Bevy app when the presentation mode changes.
use bevy::{asset::uuid_handle, prelude::*, render::view::Tonemapping, shader::Shader};
use std::{io, str::FromStr};

mod raster;
mod geometry;
mod hierarchy;
mod textures;
mod viewport;

#[derive(SystemSet, Clone, Debug, PartialEq, Eq, Hash)]
struct MaterialSync;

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
            _ => Err(io::Error::other(format!("Unknown native renderer {value}. Choose bevy, raster or ray."))),
        }
    }
}

#[derive(Component)]
pub struct SimulationCamera;

pub struct ModelicaRenderPlugin;

impl Plugin for ModelicaRenderPlugin {
    fn build(&self, app: &mut App) {
        app.init_resource::<RenderMode>()
            .add_systems(PostUpdate, camera_view.before(bevy::camera::visibility::VisibilitySystems::CheckVisibility));
        raster::install(app);
        viewport::install(app);
    }
}

fn camera_view(
    mut commands:Commands,
    mode: Res<RenderMode>,
    mut cameras: Query<(Entity, &mut Tonemapping), With<SimulationCamera>>,
) {
    for (entity,mut tonemap) in &mut cameras {
        if mode.is_changed() || tonemap.is_added() {
            commands.entity(entity).insert(viewport::camera_layers(*mode));
            *tonemap = if *mode == RenderMode::Bevy { Tonemapping::AcesFitted } else { Tonemapping::Linear };
        }
    }
}

const SURFACE: &str = include_str!("../../../../modelica/Rumoca/Rendering/Resources/Generated/surface.wgsl");
const RASTER: Handle<Shader> = uuid_handle!("2ac3dc33-b475-4dd3-aa86-bde8e7a57463");

fn shader(app: &mut App, handle: &Handle<Shader>, path: &str, source: String) {
    app.world_mut().resource_mut::<Assets<Shader>>()
        .insert(handle.id(), Shader::from_wesl(source, path))
        .expect("a UUID shader has a stable asset ID");
}

fn surface_source() -> String {
    SURFACE.replace("rumoca_", "surface_") + include_str!("surface.wesl")
}
