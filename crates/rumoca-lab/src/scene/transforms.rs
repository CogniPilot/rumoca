//! Visible raster transforms. Preserve double precision through composition,
//! then publish a single contiguous buffer for each draw list or instance batch.
use super::math::{Matrix3, Matrix4};
use glam::{DMat4, Mat4};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

const WIDTH: usize = 32;

// Four columns of world, three padded columns of the normal matrix,
// handedness, and the low part of each world translation component.
fn row(matrix: DMat4) -> [f32; WIDTH] {
    let mut out = [0.; WIDTH];
    out[..16].copy_from_slice(&matrix.as_mat4().to_cols_array());
    let normal = Matrix3::normal_of(matrix).as_mat3().to_cols_array();
    for (column, values) in normal.chunks_exact(3).enumerate() {
        let offset = 16 + 4 * column;
        out[offset..offset + 3].copy_from_slice(values);
    }
    out[28] = if matrix.determinant() < 0. { -1. } else { 1. };
    for i in 0..3 {
        out[29 + i] = (matrix.w_axis[i] - f64::from(out[12 + i])) as f32;
    }
    out
}

#[derive(Default)]
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct RasterTransforms {
    rows: Vec<[f32; WIDTH]>,
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl RasterTransforms {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn push(&mut self, world: &Matrix4) {
        self.rows.push(row(world.get()));
    }

    /// Compose only the live, column-major instance matrices. The caller
    /// supplies a slice of the active range, omitting the unused capacity.
    pub fn instances(&mut self, world: &Matrix4, local: &[f32]) -> Result<(), String> {
        let (columns, suffix) = local.as_chunks::<16>();
        if !suffix.is_empty() {
            return Err("Incomplete instance matrix".into());
        }
        let parent = world.get();
        self.rows.extend(
            columns
                .iter()
                .map(|m| row(parent * Mat4::from_cols_array(m).as_dmat4())),
        );
        Ok(())
    }

    /// Copy directly into a reusable host array. Never expose a borrowed view
    /// of WASM memory across calls that could trigger memory growth.
    #[cfg(target_arch = "wasm32")]
    pub fn flush(&mut self, target: &js_sys::Float32Array) -> Result<(), String> {
        let values = self.rows.as_flattened();
        if target.length() as usize != values.len() {
            return Err("Raster transform batch size mismatch".into());
        }
        target.copy_from(values);
        self.rows.clear();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use glam::{DMat3, DQuat, DVec3};

    #[test]
    fn precision_and_handedness_survive_world_and_instance_transforms() {
        let position = DVec3::new(20000.000_142, 12000.000_31, -15000.000_043);
        let rotation = DQuat::from_rotation_y(0.523);
        let transform =
            DMat4::from_scale_rotation_translation(DVec3::new(-2., 0.25, 4.), rotation, position);
        let parent = Matrix4::from(transform);
        let mut stream = RasterTransforms::new();
        stream.push(&parent);
        let instance = Mat4::from_translation(glam::Vec3::new(0.25, -0.02, 1.8));
        stream
            .instances(&parent, &instance.to_cols_array())
            .unwrap();
        let local = instance.as_dmat4();
        for (m, packed) in [transform, transform * local].into_iter().zip(&stream.rows) {
            assert_eq!(packed[..16], m.as_mat4().to_cols_array());
            let normal = DMat3::from_mat4(m).inverse().transpose();
            assert_eq!(packed[28], -1.);
            for i in 0..3 {
                let shift = f64::from(packed[12 + i]) + f64::from(packed[29 + i]);
                assert!((shift - m.w_axis[i]).abs() < 1e-10);
                let start = 16 + 4 * i;
                assert_eq!(packed[start..start + 3], normal.col(i).as_vec3().to_array());
                assert_eq!(packed[start + 3], 0.);
            }
        }
        assert_eq!(stream.rows.len(), 2);
    }

    #[test]
    fn singular_normals_are_zero_and_partial_records_are_rejected() {
        let world = Matrix4::from(DMat4::from_scale(DVec3::new(0., 1., 1.)));
        let mut stream = RasterTransforms::new();
        stream.push(&world);
        assert!(stream.instances(&world, &[0.; 17]).is_err());
        assert_eq!(stream.rows.len(), 1);
        assert_eq!(stream.rows[0][16..28], [0.; 12]);
        assert_eq!(stream.rows[0][28], 1.);
    }

    #[test]
    fn a_warm_draw_list_reuses_its_allocation() {
        let world = Matrix4::new();
        let mut stream = RasterTransforms::new();
        for _ in 0..517 {
            stream.push(&world);
        }
        let address = stream.rows.as_ptr();
        for _ in 0..16 {
            stream.rows.clear();
            for _ in 0..517 {
                stream.push(&world);
            }
            assert_eq!(stream.rows.as_ptr(), address);
            assert_eq!(stream.rows.as_flattened().len(), 517 * WIDTH);
        }
    }
}
