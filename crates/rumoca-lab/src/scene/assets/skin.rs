//! Linear blend skinning in glTF mesh-local coordinates. Keep live transforms
//! for the skeleton so moving a joint needs no per-vertex host calls.
use crate::scene::{math::Matrix4, vertices::write_vertex_normals};
use glam::{DMat3, DMat4, DVec3, Vec3};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

struct Vertex {
    position: DVec3,
    normal: DVec3,
    joints: [usize; 4],
    weights: [f64; 4],
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct Skin {
    mesh: Matrix4,
    vertices: Vec<Vertex>,
    bones: Vec<Matrix4>,
    inverse_bind: Vec<DMat4>,
    palette: Vec<DMat4>,
    triangles: Vec<u32>,
    has_normals: bool,
    required_bones: usize,
}

fn vector(buffer: &[f32], i: usize) -> DVec3 {
    Vec3::from_slice(&buffer[3 * i..]).as_dvec3()
}

fn normal(matrix: DMat4, source: DVec3) -> DVec3 {
    let linear = DMat3::from_mat4(matrix);
    let transformed = if linear.determinant().abs() > f64::EPSILON {
        linear.inverse().transpose() * source
    } else {
        linear * source
    };
    transformed.try_normalize().unwrap_or(source)
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Skin {
    /// Rest positions, directions and four joint influences per vertex. An
    /// absent inverse-bind stream means identity, as specified by glTF.
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(
        mesh: &Matrix4,
        positions: &[f32],
        normals: &[f32],
        joints: &[f32],
        weights: &[f32],
        bind: &[f32],
        triangles: &[u32],
    ) -> Result<Skin, String> {
        let count = positions.len() / 3;
        if positions.len() != 3 * count
            || joints.len() != 4 * count
            || weights.len() != 4 * count
            || !bind.len().is_multiple_of(16)
            || (!normals.is_empty() && normals.len() != positions.len())
        {
            return Err("Invalid glTF skin attribute lengths".into());
        }
        if !triangles.len().is_multiple_of(3) || triangles.iter().any(|&i| i as usize >= count) {
            return Err("Invalid skin triangle index".into());
        }
        let mut vertices = Vec::with_capacity(count);
        let mut required_bones = 0;
        for i in 0..count {
            let mut ids = [0; 4];
            let mut w = [0.; 4];
            for j in 0..4 {
                let id = joints[4 * i + j];
                let weight = weights[4 * i + j];
                if !(0.0..=65535.).contains(&id)
                    || id.fract() != 0.
                    || !weight.is_finite()
                    || weight < 0.
                {
                    return Err("Invalid glTF skin influence".into());
                }
                ids[j] = id as usize;
                w[j] = weight as f64;
                if weight > 0. {
                    required_bones = required_bones.max(ids[j] + 1);
                }
            }
            let sum = w.iter().sum::<f64>();
            if sum > 0. {
                for weight in &mut w {
                    *weight /= sum;
                }
            }
            let position = vector(positions, i);
            let normal = if normals.is_empty() {
                DVec3::ZERO
            } else {
                vector(normals, i)
            };
            vertices.push(Vertex {
                position,
                normal,
                joints: ids,
                weights: w,
            });
        }
        let inverse_bind = bind
            .chunks_exact(16)
            .map(|values| DMat4::from_cols_array(&std::array::from_fn(|i| values[i] as f64)))
            .collect::<Vec<_>>();
        if !inverse_bind.is_empty() && inverse_bind.len() < required_bones {
            return Err("Incomplete glTF inverse bind matrices".into());
        }
        Ok(Self {
            mesh: mesh.handle(),
            vertices,
            bones: Vec::new(),
            inverse_bind,
            palette: Vec::new(),
            triangles: triangles.to_vec(),
            has_normals: !normals.is_empty(),
            required_bones,
        })
    }

    /// Register each transform once in the exact order of skin.joints.
    pub fn bind(&mut self, bone: &Matrix4) {
        self.bones.push(bone.handle());
        self.palette.push(DMat4::IDENTITY);
    }

    pub fn deform(&mut self, positions: &mut [f32], normals: &mut [f32]) -> Result<(), String> {
        if positions.len() != 3 * self.vertices.len()
            || (!normals.is_empty() && normals.len() != positions.len())
        {
            return Err("Invalid skin destination length".into());
        }
        if self.bones.len() < self.required_bones {
            return Err("Missing glTF joint transform".into());
        }
        let parent = self.mesh.get();
        if parent.determinant() == 0. {
            return Ok(());
        }
        let inverse = parent.inverse();
        for (i, bone) in self.bones.iter().enumerate() {
            let from_bind = self.inverse_bind.get(i).copied().unwrap_or(DMat4::IDENTITY);
            self.palette[i] = inverse * bone.get() * from_bind;
        }
        for (i, v) in self.vertices.iter().enumerate() {
            let matrix = v.blend(&self.palette);
            matrix
                .transform_point3(v.position)
                .as_vec3()
                .write_to_slice(&mut positions[3 * i..]);
            if self.has_normals && !normals.is_empty() {
                normal(matrix, v.normal)
                    .as_vec3()
                    .write_to_slice(&mut normals[3 * i..]);
            }
        }
        if !self.has_normals && !normals.is_empty() {
            write_vertex_normals(positions, &self.triangles, normals)?;
        }
        Ok(())
    }
}

impl Vertex {
    fn blend(&self, palette: &[DMat4]) -> DMat4 {
        let mut out = DMat4::ZERO;
        for (&j, &weight) in self.joints.iter().zip(&self.weights) {
            if weight > 0. {
                out += palette[j] * weight;
            }
        }
        if out.w_axis.w == 0. {
            DMat4::IDENTITY
        } else {
            out
        }
    }
}
