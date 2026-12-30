//! Bind the selected world's ground-light survey to its active camera.
pub(super) mod gpu;
use super::Catalog;
use bevy::prelude::*;
use rumoca_lab::earth::{LAMP_GRID_WIDTH, LampGrid};
use rumoca_lab_bevy::earth::EarthView;

include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab-bevy/src/desktop/launch/ground_lights/generated.rs"));

#[derive(Default)]
pub(super) struct GroundLights {
    name: String,
    grid: LampGrid,
}

pub(super) fn survey(catalog: &Catalog, name: &str) -> Option<Vec<u8>> {
    let file = format!("ground-lights/{name}.bin");
    catalog
        .host
        .assets
        .as_ref()
        .and_then(|root| {
            root.parent()
                .and_then(|sim| std::fs::read(sim.join(&file)).ok())
                .or_else(|| std::fs::read(root.join(&file)).ok())
        })
        .or_else(|| embedded(name).map(<[u8]>::to_vec))
}

impl GroundLights {
    fn select(&mut self, catalog: &Catalog, name: &str) {
        if name == self.name {
            return;
        }
        self.name = name.into();
        self.grid = LampGrid::default();
        if !name.is_empty() {
            let data = survey(catalog, name).unwrap_or_default();
            if data.is_empty() || !self.grid.install(&data) {
                warn!("Ground lamp survey {name} is unavailable");
            }
        }
    }

    pub(super) fn draw(
        &mut self,
        catalog: &Catalog,
        name: &str,
        view: &mut EarthView,
        (camera, projection, pose): (&Camera, &Projection, &Transform),
    ) {
        self.select(catalog, name);
        let size = camera
            .physical_viewport_size()
            .unwrap_or(UVec2::ONE)
            .as_vec2();
        let scale = camera.target_scaling_factor().unwrap_or(1.);
        let matrix = projection.get_clip_from_view() * pose.to_matrix().inverse();
        let mut data = [0.; 25];
        data[..16].copy_from_slice(&matrix.to_cols_array());
        data[16..19].copy_from_slice(&pose.translation.to_array());
        data[19..].copy_from_slice(&[
            view.frame[60].w,
            view.frame[1].z,
            view.frame[6].x,
            size.x,
            size.y,
            scale,
        ]);
        let texels = self.grid.project(&data);
        if !texels.is_empty() {
            view.set_lamps(gpu::pixels(texels));
        }
        let height = texels.len() / 4 / LAMP_GRID_WIDTH;
        let sun = view.frame[1];
        let ray = pose.rotation.inverse() * Vec3::new(sun.x, sun.z, -sun.y);
        let lens = projection.get_clip_from_view();
        let scale = if sun.z > -0.005
            && ray.z < 0.
            && (ray.x * lens.x_axis.x).abs() < -ray.z
            && (ray.y * lens.y_axis.y).abs() < -ray.z
        {
            view.frame[61].z = -ray.x / ray.z;
            view.frame[61].w = -ray.y / ray.z;
            2. / (size.y.max(1.) * lens.y_axis.y)
        } else {
            0.
        };
        view.frame[63] = Vec4::new(size.x, size.y, height as f32, scale);
    }
}
