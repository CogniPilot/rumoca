//! Project scene lighting, jet effects and the WebGPU Frame in RasterBindings.wgsl.
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod lamp {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/scene/generated/raster_lamp.rs"));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod sky {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/scene/generated/raster_lighting.rs"));
}

const FRAME: usize = 184;
const LIGHT: usize = 14;
const BEAM: usize = 12;
const LOCAL_COUNT: usize = 4;

#[allow(dead_code, non_snake_case, unused_variables)]
mod jet {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/scene/generated/jet_view.rs"));
}

fn jet_outputs(inputs: &[f64; jet::P_LEN], names: &[&str]) -> Result<Vec<f64>, String> {
    let mut y = [0.; jet::Y_LEN];
    jet::refresh_algebraics(0., &mut y, inputs).map_err(|_| "JetView evaluation failed")?;
    Ok(names
        .iter()
        .map(|key| y[jet::y_slot(key).expect("JetView output")])
        .collect())
}

/// The box transform is local to the body. Camera rotations are in radians.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = jetView))]
pub fn jet_view(
    body: &[f64],
    eye: &[f64],
    age: f64,
    intensity: f64,
    reduced_motion: bool,
) -> Result<Vec<f64>, String> {
    if body.len() != 3 || eye.len() != 3 {
        return Err("Expected jet and camera world positions".into());
    }
    let mut inputs = [0.; jet::P_LEN];
    inputs[..3].copy_from_slice(body);
    inputs[3..6].copy_from_slice(eye);
    inputs[6..9].copy_from_slice(&[age, intensity, f64::from(reduced_motion)]);
    jet_outputs(
        &inputs,
        &[
            "visible", "power", "span", "diameter", "centerX", "centerY", "centerZ", "shake",
            "pitch", "yaw",
        ],
    )
}

/// Only the WebGL pass needs a cropped copy of the displayed framebuffer.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = jetCapture))]
pub fn jet_capture(width: f64, height: f64, x: f64, y: f64) -> Result<Vec<f64>, String> {
    let mut inputs = [0.; jet::P_LEN];
    inputs[9..].copy_from_slice(&[width, height, x, y]);
    jet_outputs(
        &inputs,
        &["captureWidth", "captureHeight", "left", "bottom"],
    )
}

struct Lighting {
    sunlight: [f32; 3],
    tint: [f32; 4],
    casts_shadow: bool,
    depth: f32,
    shafts: f32,
}

impl Lighting {
    fn project(input: &[f64; sky::P_LEN]) -> Result<Self, String> {
        let mut y = [0.; sky::Y_LEN];
        sky::refresh_algebraics(0., &mut y, input)
            .map_err(|_| "RasterLighting evaluation failed")?;
        let value = |name| y[sky::y_slot(name).expect("RasterLighting output")] as f32;
        Ok(Self {
            sunlight: ["sourceX", "sourceY", "sourceZ"].map(value),
            tint: ["red", "green", "blue", "strength"].map(value),
            casts_shadow: value("castsShadow") > 0.,
            depth: value("eyeDepth"),
            shafts: value("shaftGain"),
        })
    }
}

/// The ray renderer consumes the same twilight response in its own frame layout.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = rayDaylight))]
pub fn ray_daylight(elevation: f64, sky: bool, storm: bool) -> Result<Vec<f32>, String> {
    let lighting = Lighting::project(&[
        0.,
        0.,
        elevation,
        0.,
        1.,
        f64::from(sky),
        f64::from(storm),
        0.,
        0.,
    ])?;
    Ok(lighting.tint.to_vec())
}

/// Project before culling and return whether the sun can cast shadows.
/// Beam records already contain the world transforms of the active vehicle lamps.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = rasterLighting))]
pub fn raster_lighting(
    frame: &mut [f32],
    world: &[f64],
    beams: &[f32],
    count: usize,
) -> Result<bool, String> {
    if frame.len() != FRAME || world.len() != 12 || count > 4 || count * BEAM > beams.len() {
        return Err("Invalid raster lighting frame, world or vehicle beam count".into());
    }
    let light = Lighting::project(world.first_chunk().expect("lighting inputs"))?;
    frame[20..23].copy_from_slice(&light.sunlight);
    frame[23] = world[9] as f32;
    frame[27] = light.depth;
    frame[44] = world[10] as f32;
    frame[64..68].copy_from_slice(&light.tint);
    frame[123] = light.shafts;
    frame[128] = world[11] as f32;
    frame[131] = count as f32;
    frame[132..180].fill(0.);
    frame[132..132 + count * BEAM].copy_from_slice(&beams[..count * BEAM]);
    Ok(light.casts_shadow)
}

#[derive(Clone, Copy)]
struct ProjectedLamp {
    distance: f64,
    origin: [f32; 4],
    color: [f32; 4],
    axis: [f32; 4],
}

impl ProjectedLamp {
    fn project(eye: [f64; 3], row: &[f64], slot: usize) -> Result<Option<Self>, String> {
        let mut p = [0.; lamp::P_LEN];
        p[..3].copy_from_slice(&eye);
        p[3..14].copy_from_slice(&row[..11]);
        p[14] = f64::from(slot > 2);
        p[15] = f64::from(slot == 2);
        let mut y = [0.; lamp::Y_LEN];
        lamp::refresh_algebraics(0., &mut y, &p).map_err(|_| "RasterLamp evaluation failed")?;
        let value = |name| y[lamp::y_slot(name).expect("RasterLamp output")];
        let intensity = value("intensity") as f32;
        Ok((intensity > 0.).then(|| Self {
            distance: value("eyeRange"),
            origin: [row[0] as f32, row[1] as f32, row[2] as f32, intensity],
            color: [
                row[11] as f32,
                row[12] as f32,
                row[13] as f32,
                value("reach") as f32,
            ],
            axis: ["axisX", "axisY", "axisZ", "cone"].map(|k| value(k) as f32),
        }))
    }

    fn retain_nearest(self, selected: &mut [Option<Self>; LOCAL_COUNT]) {
        if let Some(i) = selected
            .iter()
            .position(|slot| slot.is_none_or(|s| self.distance < s.distance))
        {
            selected[i..].rotate_right(1);
            selected[i] = Some(self);
        }
    }
}

/// Two directed lamps, one beacon, then all visible scene light candidates.
/// Each source carries origin, target, power, range, angle, spot, enabled and RGB.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = rasterLamps))]
pub fn raster_lamps(frame: &mut [f32], sources: &[f64]) -> Result<(), String> {
    if frame.len() != FRAME || sources.len() < 3 * LIGHT || !sources.len().is_multiple_of(LIGHT) {
        return Err("Invalid raster frame or light records".into());
    }
    let eye = std::array::from_fn(|i| f64::from(frame[24 + i]) + f64::from(frame[180 + i]));
    frame[28..44].fill(0.);
    frame[68..123].fill(0.);
    let mut nearest = [None; LOCAL_COUNT];
    for (slot, source) in sources.chunks_exact(LIGHT).enumerate() {
        if source[10] == 0. {
            continue;
        }
        let Some(light) = ProjectedLamp::project(eye, source, slot)? else {
            continue;
        };
        match slot {
            0 | 1 => {
                let start = 28 + 8 * slot;
                frame[start..start + 4].copy_from_slice(&light.origin);
                frame[start + 4..start + 8].copy_from_slice(&light.axis);
            }
            2 => {
                frame[116..120].copy_from_slice(&light.origin);
                frame[120..123].copy_from_slice(&light.axis[..3]);
            }
            _ => light.retain_nearest(&mut nearest),
        }
    }
    for (out, light) in frame[68..116]
        .chunks_exact_mut(12)
        .zip(nearest.into_iter().flatten())
    {
        out[..4].copy_from_slice(&light.origin);
        out[4..8].copy_from_slice(&light.color);
        out[8..12].copy_from_slice(&light.axis);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn jet_falloff_preserves_the_nozzle_and_respects_reduced_motion() {
        let view =
            |distance, reduced| jet_view(&[0.; 3], &[distance, 0., 0.], 1.25, 1., reduced).unwrap();
        let cockpit = view(5., false);
        assert_eq!(cockpit[0], 0.);
        assert!((cockpit[7] - 0.0017 * 0.28).abs() < 1e-14);
        assert_eq!(view(6., false)[0], 0.);
        let near = view(30., false);
        assert_eq!(&near[..4], &[1., 1., 17., 4.]);
        assert!((near[4] + 0.5 * near[2] + 7.43).abs() < 1e-14);
        assert!(near[8] != 0. && near[9] != 0.);
        let still = view(30., true);
        assert_eq!(&still[..7], &near[..7]);
        assert_eq!(&still[7..], &[0.; 3]);
        assert_eq!(&view(72.5, false)[..3], &[1., 0.5, 11.]);
        for distance in [115., 200.] {
            let far = view(distance, false);
            assert_eq!(&far[..2], &[0., 0.]);
            assert_eq!(&far[7..], &[0.; 3]);
        }
    }

    #[test]
    fn jet_capture_fits_the_buffer_at_odd_sizes_and_offscreen() {
        assert_eq!(
            jet_capture(321., 200., -4., 2.).unwrap(),
            [321., 200., 0., 0.]
        );
        assert_eq!(
            jet_capture(1025., 769., 0., 0.).unwrap(),
            [512., 384., 257., 193.]
        );
        assert_eq!(
            jet_capture(1920., 1080., 2., -2.).unwrap(),
            [512., 384., 1408., 0.]
        );
    }

    fn source(x: f64, power: f64) -> [f64; LIGHT] {
        // Lamp at x aimed along the positive x-axis.
        [
            x,
            0.,
            0.,
            x + 3.,
            0.,
            0.,
            power,
            0.,
            std::f64::consts::FRAC_PI_3,
            1.,
            1.,
            0.1,
            0.2,
            0.3,
        ]
    }

    #[test]
    fn shadow_horizon_follows_enu_up_in_both_scene_frames() {
        let mut frame = [0.; FRAME];
        let mut world = [0.; 12];
        world[4] = 1.;
        for y_up in [0., 1.] {
            world[3] = y_up;
            for (north, up, expected) in
                [(0.7, 0.08, true), (-0.7, 0.025, false), (-0.7, -0.1, false)]
            {
                world[1] = north;
                world[2] = up;
                assert_eq!(
                    raster_lighting(&mut frame, &world, &[], 0).unwrap(),
                    expected
                );
            }
        }
        world[4] = 0.;
        assert!(raster_lighting(&mut frame, &world, &[], 0).unwrap());
    }

    #[test]
    fn twilight_and_storm_are_shared_by_both_frame_layouts() {
        let mut frame = [0.; FRAME];
        let mut world = [0.7, -0.6, 0.08, 1., 1., 1., 1., -4., 0.95, 2., 3., 0.25];
        let beams = [0.5; BEAM];
        raster_lighting(&mut frame, &world, &beams, 1).unwrap();
        assert_eq!(&frame[20..24], &[0.7, 0.08, 0.6, 2.]);
        assert_eq!(frame[27], 4.);
        assert_eq!(frame[44], 3.);
        assert_eq!(frame[123], 0.);
        assert_eq!(frame[128], 0.25);
        assert_eq!(frame[131], 1.);
        assert_eq!(&frame[132..144], &beams);
        assert_eq!(&frame[64..68], ray_daylight(0.08, true, true).unwrap());
        assert!(frame[64] > 1. && frame[65] < 1. && frame[66] < frame[65]);
        let storm = frame[67];
        world[6] = 0.;
        world[3] = 0.;
        raster_lighting(&mut frame, &world, &[], 0).unwrap();
        assert_eq!(&frame[20..24], &[0.7, -0.6, 0.08, 2.]);
        assert!((storm - 0.52 * frame[67]).abs() < 1e-7);
        assert_eq!(frame[123], 0.95);
        assert_eq!(&frame[131..180], &[0.; 49]);
        assert_eq!(ray_daylight(-1., true, false).unwrap(), [1., 1., 1., 0.]);
        assert_eq!(ray_daylight(-1., false, false).unwrap(), [1.; 4]);
        assert_eq!(ray_daylight(1., true, false).unwrap(), [1.; 4]);
        assert!(raster_lighting(&mut frame, &world, &beams, 2).is_err());
    }

    #[test]
    fn beacon_follows_eye_and_clears_when_the_light_leaves_the_scene() {
        let mut frame = [0.; FRAME];
        frame[123] = 0.5;
        frame[24] = 3.;
        let records = [source(2., 5.), [0.; LIGHT], source(0., 720.)].concat();
        raster_lamps(&mut frame, &records).unwrap();
        assert_eq!(&frame[28..36], &[2., 0., 0., 5., 1., 0., 0., 0.5]);
        assert_eq!(frame[119], 0.62);
        frame[24] = -3.;
        raster_lamps(&mut frame, &records).unwrap();
        assert_eq!(frame[119], 0.22);
        raster_lamps(&mut frame, &[0.; 3 * LIGHT]).unwrap();
        assert_eq!(&frame[28..44], &[0.; 16]);
        assert_eq!(&frame[116..124], &[0., 0., 0., 0., 0., 0., 0., 0.5]);
        assert!(raster_lamps(&mut frame, &records[1..]).is_err());
    }

    #[test]
    fn nearest_visible_lamps_have_stable_ties_and_limited_reach() {
        let mut point = source(-2., 8.);
        point[3] = -2.;
        point[9] = 0.;
        let mut dim = source(1., 4.);
        dim[10] = 0.;
        let mut short = source(10., 42.);
        short[7] = 2.;
        let mut frame = [0.; FRAME];
        let records = [
            [0.; LIGHT],
            [0.; LIGHT],
            [0.; LIGHT],
            source(3., 1.),
            source(4., 2.),
            source(3., 3.),
            point,
            source(5., 7.),
            dim,
            source(0., 0.),
            short,
            source(32., 41.),
        ];
        raster_lamps(&mut frame, records.as_flattened()).unwrap();
        assert_eq!(
            [frame[71], frame[83], frame[95], frame[107]],
            [8., 1., 3., 2.]
        );
        assert_eq!(&frame[72..80], &[0.1, 0.2, 0.3, 24., 0., 0., 0., -1.]);
        let records = [
            [0.; LIGHT],
            [0.; LIGHT],
            [0.; LIGHT],
            short,
            source(32., 41.),
        ];
        raster_lamps(&mut frame, records.as_flattened()).unwrap();
        assert_eq!(&frame[68..116], &[0.; 48]);
    }
}
