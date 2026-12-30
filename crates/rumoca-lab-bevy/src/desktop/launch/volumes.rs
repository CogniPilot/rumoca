//! Pack Modelica flow materials from the focused aircraft and its formation.
use super::{
    Catalog, Picker, Screen, SimulationCamera,
    live::{Runtime, body_pose},
    session::formation::Snapshot,
};
use bevy::{
    camera::primitives::{Frustum, Sphere},
    prelude::*,
};
use rumoca_lab::Panel;
use rumoca_lab_bevy::earth::{EarthView, FLEET_ROWS};
use serde::Deserialize;
use std::sync::LazyLock;

#[allow(dead_code, unused_variables, non_snake_case)]
mod flow_bounds {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab-bevy/src/flow_bounds.rs"
    ));
}
#[allow(dead_code, unused_variables, non_snake_case)]
mod impact_bounds {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab-bevy/src/impact_bounds.rs"
    ));
}

const START: usize = 30;
const SLOTS: usize = 5;
const STRIDE: usize = 6;
// Rows 60–63 are weather, lens and ground-light uniforms.
const FLEET_START: usize = 64;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Volume {
    entity: String,
    fleet: bool,
    kind: u8,
    drive: String,
    gain: f32,
    stop_at: String,
    min_eye_distance: f32,
    forward: f32,
    left: f32,
    up: f32,
    anchor: f32,
    length: f32,
    height: f32,
    width: f32,
    length_drive: String,
    length_gain: f32,
    spread_drive: String,
    spread_limit: f32,
    spread_gain: f32,
}

static VOLUMES: LazyLock<Vec<Volume>> = LazyLock::new(|| {
    serde_json::from_str(include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/viewer/vehicle-volumes.json"
    )))
    .expect("generated flow volumes")
});

/// Formation members share one compiled panel. Resolve its output indices
/// once and retain only the channels requested for remote flow materials.
pub(super) struct Bindings(Vec<(&'static str, usize)>);

impl Bindings {
    pub(super) fn new(panel: &Panel) -> Self {
        let mut channels = Vec::new();
        for (index, readout) in panel.readouts.iter().enumerate() {
            let name = readout.output_name;
            if !name.is_empty()
                && VOLUMES.iter().any(|v| {
                    v.fleet
                        && [
                            v.drive.as_str(),
                            &v.stop_at,
                            &v.length_drive,
                            &v.spread_drive,
                        ]
                        .contains(&name)
                })
            {
                channels.push((name, index));
            }
        }
        Self(channels)
    }

    pub(super) fn capture(&self, readouts: &[f64]) -> Vec<(&'static str, f32)> {
        self.0
            .iter()
            .filter_map(|&(name, index)| {
                let value = *readouts.get(index)? as f32;
                value.is_finite().then_some((name, value))
            })
            .collect()
    }
}

impl Volume {
    fn bounds(
        &self,
        read: impl Fn(&str) -> Option<f32>,
        eye: Vec3,
        time: f32,
        body: &Transform,
    ) -> Option<(f32, Vec3, Vec3)> {
        let stop = if self.stop_at.is_empty() {
            -1.
        } else {
            read(&self.stop_at)?
        };
        let optional = |key: &str| {
            if key.is_empty() {
                0.
            } else {
                read(key).unwrap_or(0.)
            }
        };
        let inputs: [f32; flow_bounds::P_LEN] = [
            read(&self.drive)?,
            self.gain,
            stop,
            body.translation.distance(eye),
            self.min_eye_distance,
            self.forward,
            self.left,
            self.up,
            self.anchor,
            self.length,
            self.height,
            self.width,
            optional(&self.length_drive),
            self.length_gain,
            optional(&self.spread_drive),
            self.spread_limit,
            self.spread_gain,
        ];
        let mut y = [0.; flow_bounds::Y_LEN];
        flow_bounds::refresh_algebraics(time.into(), &mut y, &inputs.map(f64::from)).ok()?;
        let value = |key| y[flow_bounds::y_slot(key).expect("FlowBounds output")] as f32;
        let intensity = value("strength");
        if intensity == 0. {
            return None;
        }
        let scale = Vec3::new(value("scaleX"), value("scaleY"), value("scaleZ"));
        let centre = body.transform_point(Vec3::new(value("x"), value("y"), value("z")));
        Some((intensity, scale, centre))
    }

    fn sample(
        &self,
        read: impl Fn(&str) -> Option<f32>,
        eye: Vec3,
        time: f32,
        body: &Transform,
        frustum: Option<&Frustum>,
    ) -> Option<[Vec4; STRIDE]> {
        let (intensity, scale, centre) = self.bounds(read, eye, time, body)?;
        if let Some(frustum) = frustum {
            let bounds = Sphere {
                center: centre.into(),
                radius: 0.5 * scale.length(),
            };
            if !frustum.intersects_sphere(&bounds, true) {
                return None;
            }
        }
        let flow = Vec4::new(self.kind as f32, intensity, time, -1.);
        Some(pack(scale, body.rotation, centre, eye, flow, 0.))
    }
}

/// Apply to the fresh navigation and impact pose, even inside the cockpit
/// where the plume is culled. The nozzle's stop channel cuts both effects.
pub(super) fn vibrate(
    catalog: Res<Catalog>,
    picker: Res<Picker>,
    runtime: Res<Runtime>,
    mut camera: Single<&mut Transform, With<SimulationCamera>>,
) {
    if picker.screen != Screen::Running {
        return;
    }
    let model = &catalog.entities[picker.entity].model;
    let Some(nozzle) = VOLUMES
        .iter()
        .find(|v| v.entity == *model && v.drive == "jetIntensity")
    else {
        return;
    };
    let Some(body) = runtime.body() else { return };
    let eye = camera.translation;
    let Some((power, ..)) =
        nozzle.bounds(|name| runtime.read(name), eye, runtime.time as f32, &body)
    else {
        return;
    };
    let [pitch, yaw] = rumoca_lab::traffic::effects::jet_rotation(
        body.translation.to_array(),
        eye.to_array(),
        runtime.time,
        power,
        picker.reduced_motion,
    );
    camera.rotate_local_x(pitch);
    camera.rotate_local_y(yaw);
}

fn pack(
    scale: Vec3,
    rotation: Quat,
    centre: Vec3,
    eye: Vec3,
    flow: Vec4,
    water: f32,
) -> [Vec4; STRIDE] {
    let local = Mat4::from_scale_rotation_translation(scale, rotation, centre).inverse();
    // Subtract world positions before rotation for small volumes far from the origin.
    let relative = local.transform_vector3(eye - centre);
    [
        local.x_axis,
        local.y_axis,
        local.z_axis,
        local.w_axis,
        flow,
        Vec4::new(water, relative.x, relative.y, relative.z),
    ]
}

fn impact(
    read: impl Fn(&str) -> Option<f32>,
    clock: f64,
    source: Vec3,
    eye: Vec3,
) -> Option<[Vec4; STRIDE]> {
    let inputs: [f64; impact_bounds::P_LEN] = [
        read("crashTime")?.into(),
        read("ditchTime").unwrap_or(-1.).into(),
        read("heightAboveAirport").unwrap_or(0.).into(),
        clock,
        -1.,
        source.x.into(),
        source.y.into(),
        source.z.into(),
    ];
    let mut y = [0.; impact_bounds::Y_LEN];
    impact_bounds::refresh_algebraics(clock, &mut y, &inputs).ok()?;
    let value = |key| y[impact_bounds::y_slot(key).expect("ImpactBounds output")] as f32;
    let intensity = value("strength");
    if intensity == 0. {
        return None;
    }
    let scale = Vec3::new(value("diameter"), value("vertical"), value("diameter"));
    let centre = Vec3::new(value("x"), value("y"), value("z"));
    let flow = Vec4::new(2., intensity, value("age"), value("floorY"));
    Some(pack(
        scale,
        Quat::IDENTITY,
        centre,
        eye,
        flow,
        value("water"),
    ))
}

fn append(view: &mut EarthView, packed: [Vec4; STRIDE]) -> bool {
    let frame = &mut view.frame;
    let slot = frame[7].w as usize;
    let start = if slot < SLOTS {
        START + slot * STRIDE
    } else {
        FLEET_START + (slot - SLOTS) * STRIDE
    };
    let Some(target) = frame[..FLEET_ROWS].get_mut(start..start + STRIDE) else {
        return false;
    };
    target.copy_from_slice(&packed);
    frame[7].w = (slot + 1) as f32;
    true
}

fn formation(model: &str, team: &Snapshot, view: &mut EarthView, frustum: &Frustum, time: f32) {
    let eye = view.frame[0].truncate();
    for (i, (peer, pilot)) in team.planes.iter().zip(team.arena.pilots()).enumerate() {
        if i == team.focus || pilot.health == 0 {
            continue;
        }
        let Ok(body) = body_pose(&peer.pose) else {
            continue;
        };
        let read = |name: &str| {
            peer.flow
                .iter()
                .find(|(key, _)| *key == name)
                .map(|(_, value)| *value)
        };
        for spec in VOLUMES.iter().filter(|v| v.fleet && v.entity == model) {
            if let Some(packed) = spec.sample(read, eye, time, &body, Some(frustum))
                && !append(view, packed)
            {
                return;
            }
        }
    }
}

pub(super) fn write(
    model: &str,
    runtime: &Runtime,
    view: &mut EarthView,
    projection: &Projection,
    camera: &Transform,
) {
    view.frame[7].w = 0.;
    let Some(body) = runtime.body() else { return };
    let eye = view.frame[0].truncate();
    let time = runtime.time as f32;
    let visible = VOLUMES
        .iter()
        .filter(|spec| spec.entity == model)
        .filter_map(|spec| spec.sample(|name| runtime.read(name), eye, time, &body, None));
    for packed in visible.take(SLOTS) {
        append(view, packed);
    }
    if VOLUMES.iter().any(|v| v.entity == model)
        && let Some(packed) = impact(
            |key| runtime.read(key),
            runtime.presentation_time(),
            body.translation,
            eye,
        )
    {
        append(view, packed);
    }
    if let Some(team) = &runtime.team {
        let frustum = projection.compute_frustum(&GlobalTransform::from(*camera));
        formation(model, team, view, &frustum, time);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::launch::session::formation::Airframe;
    use rumoca_lab::traffic::arena::Arena;

    #[test]
    fn only_visible_unfocused_aircraft_emit_their_own_committed_flows() {
        let panel = Panel::for_entity("F16").unwrap();
        let bindings = Bindings::new(&panel);
        let plane = |north, intensity, power, crash| {
            let values: Vec<_> = panel
                .readouts
                .iter()
                .map(|r| match r.output_name {
                    "jetIntensity" => intensity,
                    "afterburner" => power,
                    "nozzleOpening" => 0.73,
                    "crashTime" => crash,
                    _ => 1.,
                })
                .collect();
            Airframe {
                name: String::new(),
                body: Default::default(),
                terrain_alert: false,
                pose: [0., north, 0., 1., 0., 0., 0.],
                links: Vec::new(),
                flow: bindings.capture(&values),
            }
        };
        let planes = vec![
            plane(100., 0.6, 0., -1.),
            plane(150., 0.81, 0.66, -1.),
            plane(150., 1., 1., 0.),
            plane(-100., 1., 1., -1.),
        ];
        let arena = Arena::new(&[1, 1, 2, 2], true).unwrap();
        let mut team = Snapshot::new(arena, planes, 0, None);
        let frustum =
            Projection::Perspective(default()).compute_frustum(&GlobalTransform::IDENTITY);
        let mut view = EarthView::default();
        let model = "RumPakStd.Entities.F16.F16";
        formation(model, &team, &mut view, &frustum, 4.);
        assert_eq!(view.frame[7].w, 2.);
        assert_eq!(view.frame[START + 4], Vec4::new(4., 0.81, 4., -1.));
        let exhaust = VOLUMES
            .iter()
            .find(|v| v.entity == model && v.kind == 0)
            .unwrap();
        let start = START + STRIDE;
        assert_eq!(
            view.frame[start + 4],
            Vec4::new(0., 0.66 * exhaust.gain, 4., -1.)
        );
        let scale = view.frame[start + 1].y.recip();
        assert!((scale - (exhaust.height + exhaust.spread_gain * 0.73)).abs() < 1e-5);
        team.focus = 1;
        view.frame[7].w = 0.;
        formation(model, &team, &mut view, &frustum, 5.);
        assert_eq!(view.frame[7].w, 1.);
        assert_eq!(view.frame[START + 4].y, 0.6);
    }

    #[test]
    fn full_formation_does_not_overwrite_weather_or_lens_rows() {
        let mut view = EarthView::default();
        let reserved = START + SLOTS * STRIDE..FLEET_START;
        view.frame[reserved.clone()].fill(Vec4::ONE);
        for i in 0..SLOTS + 7 * 2 {
            assert!(append(&mut view, [Vec4::splat(i as f32); STRIDE]));
        }
        assert!(!append(&mut view, [Vec4::ZERO; STRIDE]));
        assert_eq!(view.frame[7].w, 19.);
        assert_eq!(view.frame[FLEET_START].x, SLOTS as f32);
        assert_eq!(view.frame[FLEET_ROWS - 1].x, 18.);
        assert!(
            view.frame[FLEET_ROWS..]
                .iter()
                .all(|row| *row == Vec4::ZERO)
        );
        assert!(view.frame[reserved].iter().all(|row| *row == Vec4::ONE));
    }

    #[test]
    fn local_flow_tracks_body_rotation_and_keeps_the_exit_fixed() {
        let spec = VOLUMES.iter().find(|volume| volume.kind == 0).unwrap();
        let body = Transform::from_xyz(23., 4., 52.).with_rotation(Quat::from_rotation_y(-1.3));
        let eye = body.transform_point(Vec3::new(spec.forward, spec.up, -spec.left));
        let sample = |power, stop| {
            spec.sample(
                |name| Some(if name == spec.stop_at { stop } else { power }),
                eye,
                34.,
                &body,
                None,
            )
        };
        assert!(sample(0., -1.).is_none());
        assert!(sample(1., 0.).is_none());
        for power in [0.1, 1.] {
            let data = sample(power, -1.).unwrap();
            assert_eq!(data[4].y, power * spec.gain);
            assert!((data[5].y - spec.anchor).abs() < 1e-5);
            assert!(data[5].z.abs() < 1e-5 && data[5].w.abs() < 1e-5);
        }
    }

    #[test]
    fn impact_uses_presentation_age_and_keeps_the_floor_fixed() {
        let source = Vec3::new(13., 42., -7.);
        let sample = |clock, crash, ditch| {
            impact(
                |key| match key {
                    "crashTime" => Some(crash),
                    "ditchTime" => Some(ditch),
                    "heightAboveAirport" => Some(8.),
                    _ => None,
                },
                clock,
                source,
                Vec3::ZERO,
            )
        };
        assert!(sample(4., -1., -1.).is_none());
        let land = sample(4.5, 4., -1.).unwrap();
        let water = sample(4.5, 4., 4.).unwrap();
        for (data, y, ratio, wet) in [(land, 44.8, 0.94, 0.), (water, 36.25, 0.48, 1.)] {
            let world = Mat4::from_cols(data[0], data[1], data[2], data[3]).inverse();
            assert!(
                world
                    .w_axis
                    .truncate()
                    .abs_diff_eq(Vec3::new(13.8, y, -7.), 1e-5)
            );
            assert!((world.y_axis.y / world.x_axis.x - ratio).abs() < 1e-5);
            assert_eq!(data[4].x, 2.);
            assert_eq!(data[4].z, 0.5);
            assert_eq!(data[5].x, wet);
            assert!((world.y_axis.y * data[4].w + y - 34.).abs() < 1e-5);
        }
        assert!(water[4].y < land[4].y);
        assert!(sample(12., 4., 4.).is_none());
    }

    #[test]
    fn all_declared_materials_fit_in_the_view_and_vapor_clears_the_pilot() {
        for spec in VOLUMES.iter() {
            let count = VOLUMES.iter().filter(|v| v.entity == spec.entity).count();
            assert!(count <= SLOTS);
            if spec.min_eye_distance > 0. {
                let sample = spec.sample(
                    |s| Some(if s == spec.stop_at { -1. } else { 1. }),
                    Vec3::ZERO,
                    0.,
                    &Transform::IDENTITY,
                    None,
                );
                assert!(sample.is_none());
            }
        }
    }
}
