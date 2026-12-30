// SPDX-License-Identifier: Apache-2.0
//! Body-relative beam, emissive lens and flare samples for both scene hosts.
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod beam {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/beam_pose.rs"
    ));
}
#[allow(dead_code, non_snake_case, unused_variables)]
mod lens {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/lens_power.rs"
    ));
}
#[allow(dead_code, non_snake_case, unused_variables)]
mod glow {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/lamp_glow.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod signals {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/road_signals.rs"
    ));
}
#[allow(dead_code, non_snake_case, unused_variables)]
mod optics {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/road_optics.rs"
    ));
}

/// Lens gains keyed by glTF material name, and the two headlamps' common optics.
pub struct RoadLights([f64; optics::Y_LEN]);

impl RoadLights {
    /// The switch index is defined by the drive panel. Sun up is the ENU unit vector's Z component.
    pub fn evaluate(mode: usize, sun_up: f32, brake: f32, gear: f32) -> Self {
        let mut y = [0.; signals::Y_LEN];
        let p = [mode as f64, sun_up.into(), brake.into(), gear.into()];
        signals::refresh_algebraics(0., &mut y, &p).expect("RoadSignals evaluation");
        let controls = ["beam", "position", "daytime", "stop", "reverse"]
            .map(|key| y[signals::y_slot(key).expect("RoadSignals field")]);
        let mut result = Self([0.; optics::Y_LEN]);
        optics::refresh_algebraics(0., &mut result.0, &controls).expect("RoadOptics evaluation");
        result
    }

    pub fn channel(&self, name: &str) -> f32 {
        self.0[optics::y_slot(name).expect("RoadOptics field")] as f32
    }
}

/// Azimuth, dip, pan, tilt, cone, core, power, candela and linear RGB.
/// The result holds forward, port, up, outer and inner cosines, then linear intensity.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(js_name = beamPose))]
pub fn beam_pose(inputs: &[f64], output: &mut [f32]) -> Result<(), String> {
    let p: &[f64; beam::P_LEN] = inputs.try_into().map_err(|_| "Invalid beam controls")?;
    let dst: &mut [f32; 8] = output
        .try_into()
        .map_err(|_| "Expected eight beam channels")?;
    let mut y = [0.; beam::Y_LEN];
    beam::refresh_algebraics(0., &mut y, p).map_err(|_| "BeamPose evaluation failed")?;
    *dst = [
        "forward", "left", "up", "outerCos", "innerCos", "r", "g", "b",
    ]
    .map(|field| y[beam::y_slot(field).expect("BeamPose field")] as f32);
    Ok(())
}

/// Return the emissive gain and flare alpha. The adapter supplies the authored gains.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(js_name = lensPower))]
pub fn lens_power(
    power: f64,
    emission: f64,
    opacity: f64,
    output: &mut [f32],
) -> Result<(), String> {
    let dst: &mut [f32; 2] = output
        .try_into()
        .map_err(|_| "Expected two lens channels")?;
    let mut y = [0.; lens::Y_LEN];
    lens::refresh_algebraics(0., &mut y, &[power, emission, opacity])
        .map_err(|_| "LensPower evaluation failed")?;
    *dst =
        ["intensity", "alpha"].map(|field| y[lens::y_slot(field).expect("LensPower field")] as f32);
    Ok(())
}

/// Straight white RGBA8 image, tinted separately by each lens.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(js_name = lampFlare))]
pub fn lamp_flare() -> Vec<u8> {
    let mut image = vec![255; 64 * 64 * 4];
    let alpha = glow::y_slot("alpha").expect("Glow alpha");
    let mut y = [0.; glow::Y_LEN];
    for (i, pixel) in image.chunks_exact_mut(4).enumerate() {
        let p = [(i % 64) as f64, (i / 64) as f64, 64.];
        glow::refresh_algebraics(0., &mut y, &p).expect("fixed texel domain");
        pixel[3] = (255. * y[alpha]).round() as u8;
    }
    image
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn automatic_headlights_follow_sun_while_stop_and_reverse_are_independent() {
        let day = RoadLights::evaluate(0, 0.5, 0., 1.);
        assert_eq!(day.channel("Headlights"), 0.);
        assert_eq!(day.channel("DaytimeRunningLights"), 1.8);
        let dusk = RoadLights::evaluate(0, 0.064, 0., 1.);
        assert_eq!(dusk.channel("Headlights"), 3.);
        assert_eq!(dusk.channel("intensity"), 340.);
        assert_eq!(dusk.channel("reach"), 48.);
        let off = RoadLights::evaluate(1, -1., 0.025, -1.);
        assert_eq!(off.channel("intensity"), 0.);
        assert_eq!(off.channel("BrakeLights"), 3.3);
        assert_eq!(off.channel("ReverseLights"), 2.4);
        let high = RoadLights::evaluate(4, 1., 0., 1.);
        assert_eq!(high.channel("intensity"), 650.);
        assert_eq!(high.channel("reach"), 85.);
        assert!(high.channel("outerCos") < high.channel("innerCos"));
    }

    #[test]
    fn beam_angles_are_port_positive_and_lift_is_up() {
        let mut beam = [0.; 8];
        let mut inputs = [0., 0.3, 0., 0.3, 0.4, 0.1, 0.25, 100., 1., 0.8, 0.2];
        beam_pose(&inputs, &mut beam).unwrap();
        assert_eq!(beam, [1., 0., 0., 0.4f32.cos(), 0.1f32.cos(), 25., 20., 5.]);
        inputs[2] = std::f64::consts::FRAC_PI_2;
        inputs[3] += std::f64::consts::FRAC_PI_6;
        beam_pose(&inputs, &mut beam).unwrap();
        assert!(beam[0].abs() < 1e-6 && (beam[1] - 0.8660254).abs() < 1e-6);
        assert_eq!(beam[2], 0.5);
        assert!(beam_pose(&inputs[..10], &mut beam).is_err());
    }

    #[test]
    fn lens_response_and_radial_image_preserve_transparency() {
        let mut out = [0.; 2];
        lens_power(0.5, 7., 0.95, &mut out).unwrap();
        assert_eq!(out, [3.5, 0.475]);
        lens_power(0., 4., 0.74, &mut out).unwrap();
        assert_eq!(out, [0.; 2]);
        let map = lamp_flare();
        let a = |x, y| map[(64 * y + x) * 4 + 3];
        assert_eq!(a(0usize, 0usize), 0);
        assert_eq!(a(20, 31), a(31, 43));
        assert!(a(31, 31) > a(25, 31) && a(25, 31) > a(15, 31));
    }
}
