//! Host bindings for cockpit display cadence, lens pose and survey imagery.
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

use crate::projection::scene_projection;

scene_projection!(frame, "display_frame");
scene_projection!(camera, "display_camera");
scene_projection!(chart, "display_chart");
scene_projection!(point, "display_point");

/// Eye in aircraft coordinates, instrument availability, crash time, GPU and
/// change flags, followed by the clock and previous two presentation times.
#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = displayFrame))]
pub fn display_frame(inputs: &[f64]) -> Result<Vec<f64>, String> {
    frame::sample(
        inputs.try_into().map_err(|_| "Invalid display frame")?,
        ["active", "paintHud", "paintPanel"],
    )
    .map(Vec::from)
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = displayCamera))]
pub fn display_camera(
    now: f64,
    previous: f64,
    changed: bool,
    low: bool,
    period: f64,
    slow: f64,
    depression: f64,
) -> Result<Vec<f64>, String> {
    camera::sample(
        &[
            now,
            previous,
            changed.into(),
            low.into(),
            period,
            slow,
            depression,
        ],
        ["capture", "yaw", "pitch"],
    )
    .map(Vec::from)
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = displayChart))]
pub fn display_chart(angle: f64, radius: f64, water: u32) -> Result<Vec<f64>, String> {
    let [_, r, g, b] = water.to_be_bytes();
    chart::sample(
        &[angle, radius, r.into(), g.into(), b.into()],
        [
            "turnX",
            "turnY",
            "extent",
            "red",
            "green",
            "blue",
            "shadeRed",
            "shadeGreen",
            "shadeBlue",
            "shadeAlpha",
        ],
    )
    .map(Vec::from)
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = displayPoint))]
pub fn display_point(
    east: f64,
    north: f64,
    center_east: f64,
    center_north: f64,
    radius: f64,
) -> Result<Vec<f64>, String> {
    if !radius.is_finite() || radius <= 0. {
        return Err("Invalid survey radius".into());
    }
    point::sample(
        &[east, north, center_east, center_north, radius],
        ["u", "v"],
    )
    .map(Vec::from)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::f64::consts::{FRAC_PI_2, FRAC_PI_4, SQRT_2};

    #[test]
    fn cockpit_deadlines_and_visibility() {
        let draw = |x, crash, gpu, dirty, ms| {
            display_frame(&[x, 0.9, 0., 1., crash, gpu, dirty, ms, 0., 0.]).unwrap()
        };
        assert_eq!(draw(2.7, -1., 1., 0., 14.), [1., 0., 0.]);
        assert_eq!(draw(2.7, -1., 1., 0., 15.), [1., 1., 0.]);
        assert_eq!(draw(2.7, -1., 0., 0., 31.), [1., 0., 0.]);
        assert_eq!(draw(2.7, -1., 0., 0., 32.), [1., 1., 0.]);
        assert_eq!(draw(2.7, -1., 1., 0., 100.), [1., 1., 1.]);
        assert_eq!(draw(2.7, -1., 1., 1., 0.), [1., 1., 1.]);
        assert_eq!(draw(15., -1., 1., 1., 0.), [0.; 3]);
        assert_eq!(draw(2.7, 0., 1., 1., 0.), [0.; 3]);
        assert!(display_frame(&[]).is_err());
    }

    #[test]
    fn lens_quality_and_track_up_chart() {
        let lens = |low| display_camera(110., 0., false, low, 110., 220., 0.12).unwrap();
        assert_eq!(lens(false), [1., -FRAC_PI_2, -0.12]);
        assert_eq!(lens(true)[0], 0.);
        let turn = display_chart(FRAC_PI_4, 100., 0xff0000).unwrap();
        assert!((turn[2] - 100. * SQRT_2).abs() < 1e-9);
        assert!(turn[1] < 0. && turn[0] > 0.);
        assert!((turn[3] - (0.46 + 4. * 0.54 / 255.)).abs() < 1e-9);
        assert_eq!(display_point(20., 30., 10., 20., 10.).unwrap(), [1., 0.]);
        assert!(display_point(0., 0., 0., 0., 0.).is_err());
    }
}
