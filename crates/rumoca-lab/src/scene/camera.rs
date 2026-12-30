//! Camera projections shared by the main, reflected and instrument views.
use crate::deck::helmet::{CAPACITY, Observer};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod depth {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/view_depth.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod marker {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/view_marker.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod visor {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/visor_view.rs"
    ));
}

/// Scene labels and visor symbols share the same homogeneous projection.
fn view_marker(
    matrix: &[f64],
    position: &[f64],
    width: f64,
    height: f64,
    lift: f64,
) -> Result<[f64; 6], String> {
    let (Some(point), 16) = (position.first_chunk::<3>(), matrix.len()) else {
        return Err("Expected a view-projection matrix and an ENU point".into());
    };
    let mut inputs = [0.; 22];
    inputs[..16].copy_from_slice(matrix);
    inputs[16..19].copy_from_slice(point);
    inputs[19..].copy_from_slice(&[width, height, lift]);
    let mut y = [0.; marker::Y_LEN];
    marker::refresh_algebraics(0., &mut y, &inputs).map_err(|_| "ViewMarker evaluation failed")?;
    Ok(["clipX", "clipY", "clipW", "pixelX", "pixelY", "visible"]
        .map(|name| y[marker::y_slot(name).expect("ViewMarker output")]))
}

/// One camera transform and observation per presented formation. The display
/// list consumes homogeneous coordinates even for targets behind the pilot.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
#[derive(Default)]
pub struct FlightMarkers {
    projection: [f64; 16],
    size: [f64; 2],
    observer: Observer,
    visor: bool,
    contacts: Vec<[f32; 5]>,
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl FlightMarkers {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self {
            contacts: Vec::with_capacity(CAPACITY),
            ..Self::default()
        }
    }

    pub fn begin(
        &mut self,
        matrix: &[f64],
        width: f64,
        height: f64,
        viewer: &[f64],
        cockpit: bool,
        armed: bool,
    ) -> Result<bool, String> {
        self.contacts.clear();
        self.visor = false;
        let &[seat, team, target, lock, missiles, health, finished] = viewer else {
            return Err("Expected an observed pilot and match state".into());
        };
        self.projection = matrix
            .try_into()
            .map_err(|_| "Expected a view projection")?;
        self.size = [width, height];
        self.observer = Observer {
            seat: seat as usize,
            team: team as u8,
            target: target.is_finite().then_some(target as usize),
            lock,
            missiles: missiles as u8,
            cockpit,
            armed,
        };
        self.visor =
            self.observer
                .visible(health as u8, finished != 0., self.size.map(|v| v as f32));
        Ok(self.visor)
    }

    pub fn track(
        &mut self,
        seat: usize,
        team: u8,
        health: u8,
        distance: f64,
        position: &[f64],
    ) -> Result<Option<Vec<f64>>, String> {
        let cue = self.observer.contact(seat, team, health, distance);
        let marker = self.visor && cue.marker && self.contacts.len() < CAPACITY;
        if !cue.label && !marker {
            return Ok(None);
        }
        let [width, height] = self.size;
        let [x, y, w, u, v, visible] =
            view_marker(&self.projection, position, width, height, cue.lift.into())?;
        if marker {
            self.contacts.push([
                x as f32,
                y as f32,
                w as f32,
                distance as f32,
                cue.symbol as u8 as f32,
            ]);
        }
        Ok((cue.label && visible > 0.).then(|| vec![u, v]))
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = contactRows))]
    pub fn contact_rows(&self) -> Vec<f32> {
        self.contacts.as_flattened().to_vec()
    }
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = visorView))]
pub fn visor_view(
    direction_x: f64,
    direction_z: f64,
    offset: f64,
    width: f64,
    height: f64,
    scale: f64,
) -> Result<Vec<f64>, String> {
    let mut y = [0.; visor::Y_LEN];
    visor::refresh_algebraics(
        0.,
        &mut y,
        &[direction_x, direction_z, offset, width, height, scale],
    )
    .map_err(|_| "VisorView evaluation failed")?;
    Ok([
        "bearing",
        "offset",
        "pixelsWide",
        "pixelsHigh",
        "scaleX",
        "scaleY",
    ]
    .map(|name| y[visor::y_slot(name).expect("VisorView output")])
    .to_vec())
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = contactDistance))]
pub fn contact_distance(metres: f64) -> String {
    if !metres.is_finite() {
        return String::new();
    }
    if metres < 1000. {
        format!("{} m", metres.round())
    } else {
        format!("{:.2} km", metres / 1000.)
    }
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = matchClock))]
pub fn match_clock(elapsed: f64) -> String {
    let seconds = elapsed as u64;
    format!("{}:{:02}", seconds / 60, seconds % 60)
}

fn depth_coefficients(near: f64, far: f64) -> Result<(f64, f64), String> {
    if !(near > 0. && far > near && far.is_finite()) {
        return Err("Invalid clipping range".into());
    }
    let mut y = [0.; depth::Y_LEN];
    depth::refresh_algebraics(0., &mut y, &[near, far])
        .map_err(|_| "ViewDepth evaluation failed")?;
    let value = |name| y[depth::y_slot(name).expect("ViewDepth output")];
    Ok((value("slope"), value("offset")))
}

/// Form the depth row directly in double precision, before any clip-space
/// rounding. The first 16 values project absolute coordinates. A supplied
/// camera adds a translation-free projection and split eye for nearby meshes.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = rasterProjection))]
pub fn raster_projection(
    projection: &[f64],
    near: f64,
    far: f64,
    camera: &[f64],
) -> Result<Vec<f64>, String> {
    if projection.len() != 16 || !matches!(camera.len(), 0 | 16) {
        return Err("Expected a 4x4 projection and optional 4x4 camera matrix".into());
    }
    let (slope, offset) = depth_coefficients(near, far)?;
    let mut data = Vec::with_capacity(if camera.is_empty() { 16 } else { 38 });
    data.extend_from_slice(projection);
    for column in data.chunks_exact_mut(4) {
        column[2] = slope * column[3];
    }
    data[14] += offset;
    if !camera.is_empty() {
        data.extend_from_within(..12);
        data.extend_from_slice(&[0., 0., offset, 0.]);
        let eye = &camera[12..15];
        data.extend_from_slice(eye);
        data.extend(eye.iter().map(|&x| x - f64::from(x as f32)));
    }
    Ok(data)
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod detail {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/remote_detail.rs"
    ));
}
#[allow(dead_code, non_snake_case, unused_variables)]
mod part {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/part_detail.rs"
    ));
}
#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = remoteCutoff))]
pub fn remote_cutoff(
    delta: &[f64],
    forward: &[f64],
    extent: f64,
    height: f64,
    projection: f64,
) -> Result<f64, String> {
    let (Some(delta), Some(forward)) = (delta.first_chunk::<3>(), forward.first_chunk::<3>())
    else {
        return Err("Expected two camera vectors".into());
    };
    let mut p = [0.; 9];
    p[..3].copy_from_slice(delta);
    p[3..6].copy_from_slice(forward);
    p[6..].copy_from_slice(&[extent, height, projection]);
    let mut y = [0.; detail::Y_LEN];
    detail::refresh_algebraics(0., &mut y, &p).map_err(|_| "RemoteDetail evaluation failed")?;
    Ok(y[detail::y_slot("cutoff").expect("RemoteDetail output")])
}

fn part_value(p: [f64; 6], name: &str) -> f64 {
    let mut y = [0.; part::Y_LEN];
    if part::refresh_algebraics(0., &mut y, &p).is_err() {
        return f64::NAN;
    }
    y[part::y_slot(name).expect("PartDetail output")]
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = partDiameter))]
pub fn part_diameter(radius: f64, scale: f64) -> f64 {
    part_value([radius, scale, 0., 0., 0., 0.], "diameter")
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = partLit))]
pub fn part_lit(r: f64, g: f64, b: f64, gain: f64) -> bool {
    part_value([0., 0., r, g, b, gain], "lit") > 0.
}

#[cfg_attr(target_arch="wasm32", wasm_bindgen(js_name = duelCamera))]
pub fn duel_camera(inputs: &[f64]) -> Result<Vec<f64>, String> {
    let row = inputs
        .try_into()
        .map_err(|_| "Expected aircraft, target, eye, tracking direction, times and view")?;
    Ok(crate::traffic::effects::duel_frame(row)
        .map(Vec::from)
        .unwrap_or_default())
}

#[cfg(test)]
mod tests {
    use super::*;
    use glam::{DMat4, DVec3, DVec4};

    #[test]
    fn remote_detail_uses_projected_diameter_and_preserves_lights() {
        let delta = [0., 0., -1000.];
        let facing = [0., 0., -1.];
        let cutoff = remote_cutoff(&delta, &facing, 18., 1000., 1.).unwrap();
        assert!(part_diameter(0.9, 0.2) < cutoff && part_diameter(0.9, 10.) > cutoff);
        assert!(part_lit(0., 0.5, 0., 2.) && !part_lit(0.2, 0.4, 0.3, 1.));
    }

    #[test]
    fn tracking_restarts_after_a_seek_and_slews_during_a_pass() {
        let mut inputs = [
            0., 0., 100., 0., 200., 100., 0., 100., 10., 1., 0., 0., 0., -1., 1., 0., 0.,
        ];
        let view = duel_camera(&inputs).unwrap();
        assert_eq!(&view[..3], &[0., 0., -1.]);
        assert!((view[3] - 2.9).abs() < 1e-8);
        assert_eq!(&view[4..6], &[101.5, 10.]);
        inputs[13] = 0.;
        inputs[12] = 0.1;
        let view = duel_camera(&inputs).unwrap();
        assert!((view[0] - 0.34f64.cos()).abs() < 1e-9);
        assert!((view[2] + 0.34f64.sin()).abs() < 1e-9);
        inputs[4] = 0.;
        assert!(duel_camera(&inputs).unwrap().is_empty());
    }

    #[test]
    fn visor_and_scene_labels_share_clipping_and_pixel_coordinates() {
        let mut view = DMat4::IDENTITY.to_cols_array();
        assert_eq!(
            view_marker(&view, &[0.5, 0., 0.25], 800., 600., 34.).unwrap(),
            [0.5, 0.25, 1., 600., 191., 1.]
        );
        view[15] = -1.;
        assert_eq!(view_marker(&view, &[0.; 3], 800., 600., 0.).unwrap()[5], 0.);
        let display = visor_view(1., 0., std::f64::consts::FRAC_PI_4, 801., 600., 3.).unwrap();
        assert_eq!(display, [90., 45., 1602., 1200., 2., 2.]);
        assert_eq!(match_clock(125.2), "2:05");
        assert_eq!(contact_distance(1260.), "1.26 km");
    }

    #[test]
    fn contact_rows_preserve_clip_coordinates_and_reset_on_view_changes() {
        let mut frame = FlightMarkers::new();
        let mut view = DMat4::IDENTITY.to_cols_array();
        let mut observer = [1., 1., 0., 1., 1., 100., 0.];
        let point = [0.5, 0., 0.25];
        view[15] = -1.;
        assert!(
            frame
                .begin(&view, 800., 600., &observer, true, true)
                .unwrap()
        );
        assert_eq!(frame.track(1, 1, 100, 0., &point).unwrap(), None);
        assert_eq!(frame.track(0, 2, 100, f64::NAN, &point).unwrap(), None);
        assert_eq!(frame.track(0, 2, 100, 900., &point).unwrap(), None);
        assert_eq!(frame.contact_rows(), [0.5, 0.25, -1., 900., 3.]);
        for seat in 2..CAPACITY + 5 {
            frame.track(seat, 2, 100, 13., &point).unwrap();
        }
        assert_eq!(frame.contact_rows().len(), CAPACITY * 5);
        view[15] = 1.;
        assert!(
            !frame
                .begin(&view, 800., 600., &observer, false, true)
                .unwrap()
        );
        assert_eq!(
            frame.track(0, 2, 100, 900., &point).unwrap(),
            Some(vec![600., 166.])
        );
        assert_eq!(
            frame.track(2, 1, 100, 800., &point).unwrap(),
            Some(vec![600., 191.])
        );
        assert_eq!(frame.track(3, 2, 100, 800., &[5., 0., 0.]).unwrap(), None);
        assert!(frame.contact_rows().is_empty());
        observer[6] = 1.;
        assert!(
            !frame
                .begin(&view, 800., 600., &observer, true, true)
                .unwrap()
        );
        frame.track(0, 2, 100, 900., &point).unwrap();
        assert!(frame.contact_rows().is_empty());
        assert!(
            frame
                .begin(&view[..9], 800., 600., &observer, true, true)
                .is_err()
        );
    }
    #[test]
    fn cockpit_and_runway_keep_depth_separation() {
        let (near, far) = (0.025, 24_000.);
        let lens = glam::dcamera::rh::proj::opengl::perspective(0.9, 1.7, near, far);
        let eye = DVec3::new(20_000.0027, 15_000.00123, 12_000.0001);
        let world = DMat4::from_translation(eye);
        let view = lens * world.inverse();
        let out =
            raster_projection(&view.to_cols_array(), near, far, &world.to_cols_array()).unwrap();
        let absolute = DMat4::from_cols_slice(&out);
        let relative = DMat4::from_cols_slice(&out[16..]);
        let depth = |range| relative.project_point3(-DVec3::Z * range).z as f32;
        assert_eq!(depth(near), 1.);
        assert!(depth(far).abs() < 1e-15);
        assert!(depth(2000.) > depth(2000.01));
        assert!(depth(0.5) > depth(0.50024));
        for axis in 0..3 {
            let origin = out[32 + axis] as f32;
            let tail = out[35 + axis] as f32;
            assert!((f64::from(origin) + f64::from(tail) - eye[axis]).abs() < 1e-9);
        }
        let point = DVec4::new(0.1, 0.2, -2., 1.);
        assert!((absolute * world * point).abs_diff_eq(relative * point, 1e-9));
        assert!(raster_projection(&view.to_cols_array(), near, near, &[]).is_err());
    }
}
