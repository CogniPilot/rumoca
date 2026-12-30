//! Shared sampled effects. Positions are offsets in the frame of the source.
pub mod trails;

#[cfg(not(target_arch = "wasm32"))]
crate::projection::scene_projection!(jet, "jet_view");

/// Sample just the local camera angles of the shared JetView projection.
#[cfg(not(target_arch = "wasm32"))]
pub fn jet_rotation(
    body: [f32; 3],
    eye: [f32; 3],
    time: f64,
    intensity: f32,
    reduced_motion: bool,
) -> [f32; 2] {
    let mut inputs = [0.; 13];
    inputs[..3].copy_from_slice(&body.map(f64::from));
    inputs[3..6].copy_from_slice(&eye.map(f64::from));
    inputs[6..9].copy_from_slice(&[time, intensity.into(), reduced_motion.into()]);
    jet::sample(&inputs, ["pitch", "yaw"])
        .unwrap_or_default()
        .map(|angle| angle as f32)
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod duel {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/duel_camera.rs"
    ));
}

/// Two committed ENU positions, eye, previous direction, time pair, aspect and gaze.
pub fn duel_frame(inputs: &[f64; 17]) -> Option<[f64; 9]> {
    let mut y = [0.; duel::Y_LEN];
    duel::refresh_algebraics(0., &mut y, inputs).ok()?;
    let get = |key| y[duel::y_slot(key).expect("DuelCamera output")];
    if get("valid") < 0.5 {
        return None;
    }
    Some(
        [
            "alongX", "alongY", "alongZ", "cameraX", "cameraY", "cameraZ", "aimX", "aimY", "aimZ",
        ]
        .map(get),
    )
}

pub use crate::deck::instruments::{
    ImpactEvent::Input as ImpactEvent, ImpactMotion::Input as ImpactMotion,
    SpectatorFrame::Input as SpectatorFrame,
};

#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod emission {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/emission.rs"));
}

#[rustfmt::skip]
#[allow(dead_code, unused_variables, non_snake_case)]
mod impact_selection {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/impact_selection.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, unused_variables, non_snake_case)]
mod impact {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/impact_view.rs"));
}
#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod motion {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/particle_motion.rs"));
}

#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod breakup {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/breakup_view.rs"));
}

#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod wake {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/wake_sample.rs"));
}

/// Flame offset, scale, alpha, angle, smoke density, highlight and length.
pub fn wake_sample(time: f64, inputs: [f64; 5]) -> [f32; 9] {
    let mut y = [0.; wake::Y_LEN];
    if wake::refresh_algebraics(time, &mut y, &inputs).is_err() {
        return [0.; 9];
    }
    [
        "forward", "left", "up", "diameter", "opacity", "angle", "smoke", "hot", "plume",
    ]
    .map(|channel| y[wake::y_slot(channel).expect("WakeSample output")] as f32)
}

/// Visual displacement, angles, eye offset and residual effects.
pub fn breakup_view(inputs: [f64; 7]) -> [f32; 14] {
    let mut y = [0.; breakup::Y_LEN];
    if breakup::refresh_algebraics(0., &mut y, &inputs).is_err() {
        return [0.; 14];
    }
    [
        "east",
        "north",
        "up",
        "roll",
        "pitch",
        "yaw",
        "viewEast",
        "viewNorth",
        "viewUp",
        "fire",
        "smoke",
        "visible",
        "rest",
        "onGround",
    ]
    .map(|channel| y[breakup::y_slot(channel).expect("BreakupView output")] as f32)
}

/// Strength and lateral bias of a replacement camera impulse, if accepted.
pub fn impact_selection(
    burst: bool,
    part: usize,
    previous_strength: f64,
    interval: f64,
) -> Option<[f64; 2]> {
    let mut y = [0.; impact_selection::Y_LEN];
    let inputs = [f64::from(burst), part as f64, previous_strength, interval];
    impact_selection::refresh_algebraics(0., &mut y, &inputs).ok()?;
    let response = ["strength", "side"]
        .map(|channel| y[impact_selection::y_slot(channel).expect("ImpactSelection output")]);
    (response[0] > 0.).then_some(response)
}

/// Local pitch, yaw, roll in radians and right, up, back in metres.
pub fn impact_view(time: f64, inputs: [f64; 5]) -> [f32; 6] {
    let mut y = [0.; impact::Y_LEN];
    if impact::refresh_algebraics(time, &mut y, &inputs).is_err() {
        return [0.; 6];
    }
    ["pitch", "yaw", "roll", "right", "up", "back"]
        .map(|channel| y[impact::y_slot(channel).expect("ImpactView output")] as f32)
}

/// Diameter, opacity, rotation, ENU offset, and velocity carry time.
pub fn particle_motion(kind: f64, age: f64, seed: f64, intensity: f64) -> [f32; 7] {
    let mut y = [0.; motion::Y_LEN];
    if motion::refresh_algebraics(0., &mut y, &[kind, age, seed, intensity]).is_err() {
        return [0.; 7];
    }
    [
        "diameter", "opacity", "angle", "east", "north", "height", "carry",
    ]
    .map(|channel| y[motion::y_slot(channel).expect("ParticleMotion output")] as f32)
}

/// Sample a complete event stream into the same instance rows as retained trails.
/// Positions and velocities enter in ENU. The output buffer uses the scene axes.
pub fn event_rows(
    rows: &mut Vec<trails::Billboard>,
    stream: &crate::deck::ParticleStream,
    age: f64,
    id: f64,
    position: [f64; 3],
    velocity: [f64; 3],
) {
    rows.clear();
    let [x, y, z] = position;
    let [vx, vy, vz] = velocity;
    let mut y_slots = [0.; emission::Y_LEN];
    let slots = [
        "east", "north", "up", "layer", "diameter", "opacity", "angle",
    ]
    .map(|name| emission::y_slot(name).expect("Emission output"));
    for ordinal in 0..stream.count {
        let inputs = [
            f64::from(stream.kind),
            age,
            id,
            ordinal as f64,
            stream.intensity,
            f64::from(stream.ember),
            stream.seed_scale,
            x,
            y,
            z,
            vx,
            vy,
            vz,
        ];
        if emission::refresh_algebraics(0., &mut y_slots, &inputs).is_err() {
            continue;
        }
        let [east, north, up, layer, size, opacity, angle] = slots.map(|slot| y_slots[slot] as f32);
        if opacity > 0. {
            rows.push([
                east, up, -north, layer, size, opacity, angle, 1., 1., 1., 1.,
            ]);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn event_streams_match_individual_samples_and_leave_no_stale_rows() {
        let position = [33., 42., 120.];
        let velocity = [30., 18., 7.];
        let mut rows = Vec::new();
        let mut released = 0;
        for stream in crate::deck::PARTICLE_STREAMS {
            event_rows(&mut rows, stream, 0., 42., position, velocity);
            assert_eq!(rows.len(), stream.count, "{}", stream.event);
            if stream.event == "out" {
                assert_eq!(stream.also, "fuel");
                released += rows.len();
            }
            event_rows(&mut rows, stream, 0.01, 42., position, velocity);
            let row = rows[0];
            if stream.ember {
                assert_eq!(&row[..4], &[33., 120., -42., 2.]);
            } else {
                let old = particle_motion(
                    f64::from(stream.kind),
                    0.01,
                    42. * stream.seed_scale,
                    stream.intensity,
                );
                assert_eq!(&row[4..7], &old[..3]);
                for (axis, actual) in [row[0], -row[2], row[1]].into_iter().enumerate() {
                    let target = position[axis]
                        + f64::from(old[3 + axis])
                        + velocity[axis] * f64::from(old[6]);
                    assert!((f64::from(actual) - target).abs() < 1e-5);
                }
            }
            event_rows(&mut rows, stream, 5., 42., position, velocity);
            assert!(rows.is_empty());
        }
        assert_eq!(released, 89);
    }

    #[test]
    fn outside_view_stays_above_the_ground_and_outlasts_the_fire() {
        for age in [0., 0.1, 1., 2., 4., 9.] {
            let v = breakup_view([age, 0., 180., 0., -45., 67., 14.]);
            assert!(v[2] >= -66.5 && v[2] + v[8] >= -65.);
            assert!(v[6].hypot(v[7]) > 14.);
            if age >= 9. {
                assert_eq!(v[9..11], [0., 0.]);
            }
        }
    }

    #[test]
    fn high_speed_ground_hit_settles_with_signed_clearance() {
        for height in [-11., 0., 5.79] {
            let sample = |t| breakup_view([t, 0., 182., 33., -198., height, 1.]);
            let stop = sample(1.5);
            assert!((height as f32 + stop[2] - 0.5).abs() < 0.001);
            assert_eq!(&stop[12..], &[1., 1.]);
            assert!((sample(7.)[0] - stop[0]).abs() < 0.01);
            assert!(stop[8] > 1.45);
        }
    }

    #[test]
    fn burst_blocks_sparks_until_the_heavy_impulse_ends() {
        for (part, side) in [1., -1., 1., -1., 0., 0., 0.].into_iter().enumerate() {
            assert_eq!(impact_selection(true, part, 1., 0.1), Some([1., side]));
            assert_eq!(impact_selection(false, part, 1., 1.249), None);
            assert_eq!(impact_selection(false, part, 1., 1.25), Some([0.46, side]));
            assert_eq!(impact_selection(false, part, 0.46, 0.), Some([0.46, side]));
        }
    }

    #[test]
    fn attached_flame_tapers_aft_and_damage_vibration_survives_the_kick() {
        let root = wake_sample(1., [0., 0., 4., 0., 220.]);
        let tip = wake_sample(1., [0., 1., 4., 0., 220.]);
        assert_eq!(&root[..3], &[0.; 3]);
        assert!(tip[0] < -3. && tip[3] < root[3] && tip[4] == 0.);
        assert!(wake_sample(1., [0., 1., 4., 0., 0.])[2] > 0.9);
        let shake = |time, hp, part| impact_view(time, [8., 0., 0., hp, part]);
        assert_eq!(shake(9., 100., 100.), [0.; 6]);
        assert_eq!(shake(9., 0., 0.), [0.; 6]);
        assert_ne!(shake(9., 41., 80.), shake(10., 41., 80.));
        assert_ne!(shake(9., 74., 0.), [0.; 6]);
    }

    #[test]
    fn local_impulse_rings_down_and_clears() {
        let impact_view = |t, s, side| super::impact_view(t, [t, s, side, 100., 100.]);
        for age in [-1., 1.25, 2., 20.] {
            assert_eq!(impact_view(age, 1., 1.), [0.; 6]);
        }
        let left = impact_view(0., 1., 1.);
        let right = impact_view(0., 1., -1.);
        assert!(left[2] * right[2] < 0.);
        assert_eq!(impact_view(0., 0., -1.), [0.; 6]);
        let light = impact_view(0., 0.46, 1.);
        assert!(left[0] > 4. * light[0] && left[2] > 4. * light[2]);
        assert_eq!(impact_view(0.7, 0.46, 1.), [0.; 6]);
        assert!(impact_view(0.7, 1., 1.).iter().any(|v| v.abs() > 0.003));
        assert!(impact_view(1.15, 1., 1.).iter().all(|v| v.abs() < 0.002));
    }

    #[test]
    fn trails_stay_behind_and_fade_after_release() {
        let start = particle_motion(1., 0., 13., 0.9);
        let coast = particle_motion(1., 1., 13., 0.9);
        assert!(start[0] < coast[0] && start[1] > coast[1] && coast[1] > 0.);
        assert_eq!(coast[6], 0.);
        for kind in 0..8 {
            let time = |age| particle_motion(f64::from(kind), age, 17., 1.);
            assert_eq!(time(-0.02)[1], 0.);
            assert_eq!(time(5.)[1], 0.);
            assert!(time(0.04).iter().all(|v| v.is_finite()));
        }
    }
}
