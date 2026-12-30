//! Decode the authored body-relative beams into the Earth material frame.
use super::live::Runtime;
use bevy::prelude::*;
use rumoca_lab::earth::beams::beam_pose;
use rumoca_lab_bevy::earth::{BODY_BEAMS, EarthView};
use serde::Deserialize;
use std::sync::LazyLock;

mod lenses;
mod road;

pub(super) fn register(app: &mut App) {
    lenses::register(app);
    road::register(app);
}

#[derive(Deserialize)]
struct Lamp {
    entity: String,
    lens: String,
    power: String,
    alternate: String,
    color: String,
    lift: f32,
    diameter: f32,
    emission: f64,
    opacity: f64,
    #[serde(flatten)]
    source: Source,
}

#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "lowercase")]
enum Source {
    Beam(Beam),
    Lens,
}

static LAMPS: LazyLock<Vec<Lamp>> = LazyLock::new(|| {
    serde_json::from_str(include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/viewer/vehicle-beams.json"
    )))
    .expect("generated vehicle lighting")
});

impl Lamp {
    fn tint(&self) -> LinearRgba {
        Srgba::hex(&self.color).expect("Modelica lamp color").into()
    }
}

#[derive(Deserialize)]
struct Beam {
    #[serde(rename = "panOutput")]
    pan_output: String,
    #[serde(rename = "tiltOutput")]
    tilt_output: String,
    azimuth: f64,
    forward: f32,
    left: f32,
    up: f32,
    dip: f64,
    angle: f64,
    core: f64,
    distance: f32,
    intensity: f64,
}

pub(super) struct Beams(Vec<(&'static Lamp, &'static Beam, Vec3)>);

impl Default for Beams {
    fn default() -> Self {
        Self(
            LAMPS
                .iter()
                .filter_map(|lamp| {
                    let Source::Beam(spec) = &lamp.source else {
                        return None;
                    };
                    let tint = lamp.tint();
                    Some((lamp, spec, Vec3::new(tint.red, tint.green, tint.blue)))
                })
                .collect(),
        )
    }
}

impl Beams {
    pub(super) fn write(&self, model: &str, runtime: &Runtime, view: &mut EarthView) {
        view.frame[7].z = 0.;
        let Some(body) = runtime.body() else { return };
        for (lamp, spec, color) in &self.0 {
            if lamp.entity != model || view.frame[7].z >= BODY_BEAMS as f32 {
                continue;
            }
            let power = runtime.read(&lamp.power).unwrap_or(0.);
            if power <= 0. {
                continue;
            }
            let origin = body.transform_point(Vec3::new(spec.forward, spec.up, -spec.left));
            let controls = [
                spec.azimuth,
                spec.dip,
                f64::from(runtime.read(&spec.pan_output).unwrap_or(0.)),
                f64::from(runtime.read(&spec.tilt_output).unwrap_or(0.)),
                spec.angle,
                spec.core,
                f64::from(power),
                spec.intensity,
                f64::from(color.x),
                f64::from(color.y),
                f64::from(color.z),
            ];
            let mut projected = [0.; 8];
            beam_pose(&controls, &mut projected).expect("generated beam optics");
            let [forward, left, up, cone, core, r, g, b] = projected;
            let direction = body.rotation * Vec3::new(forward, up, -left);
            view.push_beam(
                origin.extend(spec.distance),
                direction.extend(cone),
                Vec4::new(r, g, b, core),
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn active_lamps_are_inside_the_deployed_cones() {
        let beams = Beams::default();
        assert!(!beams.0.is_empty());
        for (_, spec, color) in beams.0 {
            assert!(spec.dip > 0. && spec.dip < spec.angle);
            assert!(spec.core > 0. && spec.core < spec.angle);
            assert!(spec.distance > 0. && spec.intensity > 0. && color.min_element() > 0.);
        }
    }
}
