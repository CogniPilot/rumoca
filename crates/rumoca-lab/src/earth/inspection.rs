//! Rendered waves and local hull displacement sampled in world coordinates.
use super::{SPECTRUM_CELLS as CELLS, SPECTRUM_SIDE as SIDE};
use super::{bound_wake as wake, water_cell as cell, water_grid as grid, water_patch as patch};
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::wasm_bindgen;

pub const WAVE_SIDE: usize = 25;
pub const WAVE_POINTS: usize = WAVE_SIDE * WAVE_SIDE;
pub const WAVE_INPUTS: usize = 6 + CELLS;

pub const WAKE_SIDE: usize = 49;
pub const WAKE_POINTS: usize = WAKE_SIDE * WAKE_SIDE;
pub const WAKE_INPUTS: usize = wake::P_LEN - 6;

/// The wake is hull relative and independent of the spectral grid stamp.
pub fn inspect_wake(
    sources: &[f32],
    center: [f64; 2],
    tide: f64,
    output: &mut [[f32; 3]; WAKE_POINTS],
) -> Option<[f32; 2]> {
    if sources.len() != WAKE_INPUTS || !sources.iter().all(|value| value.is_finite()) {
        return None;
    }
    let mut args = [0.; wake::P_LEN];
    args[2..6].copy_from_slice(&[WAKE_SIDE as f64, center[0], center[1], tide]);
    for (src, dst) in sources.iter().zip(&mut args[6..]) {
        *dst = f64::from(*src);
    }
    let mut y = [0.; wake::Y_LEN];
    let mut limits = [f32::INFINITY, f32::NEG_INFINITY];
    let [east, north, up, cm] = ["east", "north", "up", "heightCm"]
        .map(|field| wake::y_slot(field).expect("BoundWake output"));
    for (index, point) in output.iter_mut().enumerate() {
        args[0] = (index % WAKE_SIDE) as f64;
        args[1] = (index / WAKE_SIDE) as f64;
        wake::refresh_algebraics(0., &mut y, &args).ok()?;
        *point = [y[east] as f32, y[north] as f32, y[up] as f32];
        limits[0] = limits[0].min(y[cm] as f32);
        limits[1] = limits[1].max(y[cm] as f32);
    }
    Some(limits)
}

/// Flatten nonzero source intervals for a host line layer.
pub fn wake_sources(
    sources: &[f32],
    center: [f64; 2],
    tide: f64,
    output: &mut Vec<[f32; 7]>,
) -> Option<()> {
    use super::wake_source as model;
    if sources.len() != WAKE_INPUTS {
        return None;
    }
    let mut args = [0.; model::P_LEN];
    args[..4].copy_from_slice(&[center[0], center[1], tide, f64::from(sources[0])]);
    let mut y = [0.; model::Y_LEN];
    output.clear();
    for section in sources[3..].chunks_exact(6) {
        for (to, src) in args[4..].iter_mut().zip(section) {
            *to = f64::from(*src);
        }
        model::refresh_algebraics(0., &mut y, &args).ok()?;
        if y[6] != 0. {
            output.push(y.map(|v| v as f32));
        }
    }
    Some(())
}

/// Use the same Modelica contours at every resolution. Corners are passed
/// around the perimeter so the evaluator can disambiguate saddle cells.
pub fn wake_contours(
    grid: &[[f32; 3]],
    side: usize,
    tide: f64,
    output: &mut Vec<[f32; 7]>,
) -> Option<()> {
    use super::contour_model as model;
    if side < 2 || side.checked_mul(side)? != grid.len() {
        return None;
    }
    let mut args = [0.; model::P_LEN];
    args[12] = tide;
    let mut y = [0.; model::Y_LEN];
    output.clear();
    for row in 0..side - 1 {
        for col in 0..side - 1 {
            let i = row * side + col;
            let corners = [grid[i], grid[i + 1], grid[i + side + 1], grid[i + side]];
            if corners.iter().all(|p| p[2] == corners[0][2]) {
                continue;
            }
            for (dst, src) in args[..12].iter_mut().zip(corners.into_iter().flatten()) {
                *dst = f64::from(src);
            }
            model::refresh_algebraics(0., &mut y, &args).ok()?;
            for segment in y.chunks_exact(7).take_while(|row| row[6] != 0.) {
                output.push(std::array::from_fn(|j| segment[j] as f32));
            }
        }
    }
    Some(())
}

#[derive(Clone, Copy)]
pub enum WaveLayer {
    Combined,
    Wind,
    Swell,
}

struct WaveTile<'a> {
    tide: f32,
    spacing: f32,
    swell: [f32; 4],
    incident: &'a [f32],
    layer: WaveLayer,
}

impl WaveTile<'_> {
    fn height(&self, point: [f64; 2], eye: [f64; 2], [column, row]: [f64; 2]) -> Option<f64> {
        let [mut amplitude, phase, ke, kn] = self.swell.map(f64::from);
        if matches!(self.layer, WaveLayer::Wind) {
            amplitude = 0.;
        }
        let corner = |x: usize, y: usize| match self.layer {
            WaveLayer::Swell => 0.,
            _ => f64::from(self.incident[SIDE * (y % SIDE) + x % SIDE]),
        };
        let (i, j) = (column as usize, row as usize);
        let args = [
            point[0],
            point[1],
            eye[0],
            eye[1],
            f64::from(self.tide),
            amplitude,
            phase,
            ke,
            kn,
            column,
            row,
            f64::from(self.spacing),
            corner(i, j),
            corner(i + 1, j),
            corner(i, j + 1),
            corner(i + 1, j + 1),
        ];
        let mut wave = [0.; patch::Y_LEN];
        patch::refresh_algebraics(0., &mut wave, &args).ok()?;
        let height = wave[patch::y_slot("height")?];
        height.is_finite().then_some(height)
    }
}

/// Signed clearance above the same unquantized wave tile used for rendering.
/// Unlike inspection mesh vertices, the eye must not snap to a half-metre grid.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(js_name = waterEyeHeight))]
pub fn water_eye_height(
    east: f64,
    north: f64,
    up: f64,
    tide: f32,
    spacing: f32,
    swell: &[f32],
    incident: &[f32],
) -> Option<f64> {
    if ![east, north, up].into_iter().all(f64::is_finite) || !tide.is_finite() {
        return None;
    }
    if spacing == 0. {
        return Some(up - f64::from(tide));
    }
    if !spacing.is_finite() || spacing < 0. || incident.len() != CELLS {
        return None;
    }
    let tile = WaveTile {
        tide,
        spacing,
        swell: swell.try_into().ok()?,
        incident,
        layer: WaveLayer::Combined,
    };
    let point = [east, north];
    let mut uv = [0.; cell::Y_LEN];
    cell::refresh_algebraics(0., &mut uv, &[east, north, f64::from(spacing)]).ok()?;
    let cell = [uv[cell::y_slot("column")?], uv[cell::y_slot("row")?]];
    Some(up - tile.height(point, point, cell)?)
}

/// Centre the small inspection window on the body. The view camera still
/// determines the attenuation of distant parts of the surface.
pub fn inspect_water(
    data: &[f32],
    center: [f64; 2],
    eye: [f64; 2],
    layer: WaveLayer,
    output: &mut [[f32; 3]; WAVE_POINTS],
) -> Option<()> {
    if data.len() != WAVE_INPUTS || data[1] <= 0. || !data.iter().all(|x| x.is_finite()) {
        return None;
    }
    let spacing = f64::from(data[1]);
    let tile = WaveTile {
        tide: data[0],
        spacing: data[1],
        swell: data[2..6].try_into().ok()?,
        incident: &data[6..],
        layer,
    };
    let [east, north, column, row] = ["east", "north", "column", "row"]
        .map(|field| grid::y_slot(field).expect("WaterGrid output"));
    let mut uv = [0.; grid::Y_LEN];
    // The ocean mesh has 192 subdivisions on [-1, 1].
    let unit = |i: usize| (i as f64 - (WAVE_SIDE / 2) as f64) / 96.;
    for (index, point) in output.iter_mut().enumerate() {
        let grid_args = [
            unit(index % WAVE_SIDE),
            unit(index / WAVE_SIDE),
            center[0],
            center[1],
            SIDE as f64 * spacing,
            SIDE as f64,
        ];
        grid::refresh_algebraics(0., &mut uv, &grid_args).ok()?;
        let height = tile.height([uv[east], uv[north]], eye, [uv[column], uv[row]])?;
        *point = [uv[east] as f32, uv[north] as f32, height as f32];
    }
    Some(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn near_field_uses_section_rows_and_rotates_with_the_hull() {
        let mut sources = [0.; WAKE_INPUTS];
        let mut points = [[0.; 3]; WAKE_POINTS];
        let center = [4., -2.];
        const MID: usize = WAKE_POINTS / 2;
        inspect_wake(&sources, center, 0.25, &mut points).unwrap();
        assert!(points.iter().all(|p| p[2] == 0.25));
        sources[0] = std::f32::consts::FRAC_PI_2;
        sources[1] = 2.;
        sources[9..15].copy_from_slice(&[-1., 0., 1., 0.03, 0., 0.4]);
        inspect_wake(&sources, center, 0.25, &mut points).unwrap();
        let mut lines = Vec::new();
        wake_sources(&sources, center, 0.25, &mut lines).unwrap();
        assert_eq!(lines, [[4., -3., 0.25, 4., -2., 0.25, 1.]]);
        let height = points[MID][2];
        assert!(height > 0.25);
        assert_eq!(points[MID + 6][..2], [4., -1.]);
        assert_eq!(points[0][2], 0.25);
        sources[1] = -2.;
        inspect_wake(&sources, center, 0.25, &mut points).unwrap();
        assert!((height + points[MID][2] - 0.5).abs() < 1e-6);
        assert!(inspect_wake(&sources[1..], center, 0., &mut points).is_none());
    }

    #[test]
    fn displacement_grid_encloses_the_forward_source_on_a_long_hull() {
        let mut sources = [0.; WAKE_INPUTS];
        sources[1] = 4.;
        sources[39..45].copy_from_slice(&[4.3, 0., 0.5, 0.03, 5.48, 0.49]);
        let mut points = [[0.; 3]; WAKE_POINTS];
        inspect_wake(&sources, [0., 0.], 0., &mut points).unwrap();
        assert!(points.iter().any(|p| p[0] > 5.48 && p[2].abs() > 0.001));
        assert_eq!(points[0][2], 0.);
    }

    #[test]
    fn contours_are_signed_and_do_not_bridge_a_saddle() {
        let mut lines = Vec::new();
        let mut patch = [
            [0., 0., 0.99],
            [1., 0., 1.01],
            [0., 1., 0.99],
            [1., 1., 1.01],
        ];
        wake_contours(&patch, 2, 1., &mut lines).unwrap();
        assert_eq!(lines.len(), 2);
        for (line, x) in lines.iter().zip([0.25, 0.75]) {
            assert!((line[0] - x).abs() < 1e-5 && (line[3] - x).abs() < 1e-5);
            assert!((line[2] - 1. - line[6]).abs() < 1e-5);
            assert_eq!(line[1], 0.);
            assert_eq!(line[4], 1.);
        }
        patch[2][2] = 1.01;
        patch[3][2] = 0.99;
        wake_contours(&patch, 2, 1., &mut lines).unwrap();
        assert_eq!(lines.len(), 4);
        for line in &lines {
            assert!((line[0] - line[3]).abs() < 0.3);
            assert!((line[1] - line[4]).abs() < 0.3);
        }
        patch.fill([0., 0., 1.]);
        wake_contours(&patch, 2, 1., &mut lines).unwrap();
        assert!(lines.is_empty());
    }

    #[test]
    fn camera_follows_incident_crests_across_the_periodic_seam_without_grid_snapping() {
        let mut incident = [0.; CELLS];
        let swell = [0.5, std::f32::consts::FRAC_PI_2, 0., 0.];
        let height = |east, north, tile: &[f32]| {
            water_eye_height(east, north, 0.875, 0.25, 2., &swell, tile).unwrap()
        };
        assert!((height(-0.25, -0.5, &incident) - 0.125).abs() < 1e-10);
        incident[CELLS - 1] = 1.;
        incident[0] = 0.5;
        // The four corners are at (-2,-2), (0,-2), (-2,0), (0,0).
        let expected = 0.125 - (0.125 * 0.25 + 0.875 * 0.75 * 0.5);
        for [east, north] in [[-0.25, -0.5], [63.75, 63.5]] {
            assert!((height(east, north, &incident) - expected).abs() < 1e-10);
        }
        incident.fill(-0.25);
        assert!((height(0., 0., &incident) - 0.375).abs() < 1e-10);
        assert!(water_eye_height(0., 0., 1., 0., 2., &swell, &incident[..5]).is_none());
        assert_eq!(
            water_eye_height(0., 0., 1., 0.25, 0., &swell, &[]),
            Some(0.75)
        );
    }

    #[test]
    fn inspection_wraps_negative_coordinates_and_separates_swell() {
        let mut data = [0.; WAVE_INPUTS];
        data[..6].copy_from_slice(&[1., 2., 0.75, std::f32::consts::FRAC_PI_2, 0., 0.]);
        data[6 + 31 + 32] = 0.5;
        let center = [-2., 2.];
        let mut points = [[0.; 3]; WAVE_POINTS];
        for (layer, height) in [
            (WaveLayer::Combined, 2.25),
            (WaveLayer::Wind, 1.5),
            (WaveLayer::Swell, 1.75),
        ] {
            inspect_water(&data, center, center, layer, &mut points).unwrap();
            assert_eq!(points[WAVE_POINTS / 2], [-2., 2., height]);
        }
        data[1] = 0.;
        assert!(inspect_water(&data, center, center, WaveLayer::Wind, &mut points).is_none());
    }
}
