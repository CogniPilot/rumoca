//! Encode one changed material group into the ray traversal's triangle layout.
use super::{RayHierarchy, STRIDE};
use crate::projection::scene_projection;
use glam::{DMat4, DVec3, Vec3};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

scene_projection!(finish, "ray_finish");
scene_projection!(normal, "ray_normalcode");

const PLACEMENT: usize = 19;

struct Geometry<'a> {
    positions: &'a [[f32; 3]],
    indices: &'a [u32],
    colors: &'a [[f32; 3]],
    uv: &'a [[f32; 2]],
    normals: &'a [[f32; 3]],
    codes: Vec<f32>,
}

impl Geometry<'_> {
    fn code(&mut self, index: usize) -> Result<f32, String> {
        let code = &mut self.codes[index];
        if *code < 0. {
            *code = normal::sample(&self.normals[index].map(f64::from), ["code"])?[0] as f32;
        }
        Ok(*code)
    }

    fn write(
        &mut self,
        triangle: &mut [f32; STRIDE],
        first: usize,
        transform: Option<&DMat4>,
        tint: Vec3,
        instance: DVec3,
    ) -> Result<(), String> {
        let mut color = DVec3::ZERO;
        for k in 0..3 {
            let index = self
                .indices
                .get(first + k)
                .map_or(first + k, |i| *i as usize);
            let p = self
                .positions
                .get(index)
                .ok_or("Ray index exceeds vertex count")?;
            let vertex = Vec3::from_array(*p);
            let point =
                transform.map_or(vertex, |m| m.transform_point3(vertex.as_dvec3()).as_vec3());
            point.write_to_slice(&mut triangle[4 * k..]);
            if let Some(st) = self.uv.get(index) {
                triangle[16 + 2 * k..18 + 2 * k].copy_from_slice(st);
            }
            if let Some(rgb) = self.colors.get(index) {
                color += Vec3::from_array(*rgb).as_dvec3();
            }
            if !self.codes.is_empty() {
                let code = self.code(index)?;
                triangle[[11, 15, 22][k]] = [-1., 1., 1.][k] * code;
            }
        }
        // Round at each material multiplication, as in the float upload.
        let base = if self.colors.is_empty() {
            tint
        } else {
            (tint.as_dvec3() * (color / 3.)).as_vec3()
        };
        (base.as_dvec3() * instance)
            .as_vec3()
            .write_to_slice(&mut triangle[12..]);
        Ok(())
    }
}

fn attributes<const N: usize>(stream: &[f32], vertices: usize) -> Result<&[[f32; N]], String> {
    let (values, extra) = stream.as_chunks::<N>();
    if !extra.is_empty() || (!values.is_empty() && values.len() < vertices) {
        return Err("Invalid ray attribute dimensions".into());
    }
    Ok(values)
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl RayHierarchy {
    /// Expand local transforms in a single batch. Shared meshes include their
    /// world transform, baked instances stay in mesh coordinates.
    pub fn placements(
        origin: &[f64],
        transforms: &[f32],
        colors: &[f32],
        count: usize,
    ) -> Result<Vec<f64>, String> {
        let (transforms, rem) = transforms.as_chunks::<16>();
        let colors = attributes::<3>(colors, count)?;
        if !rem.is_empty() || transforms.len() < count || !matches!(origin.len(), 0 | 16) {
            return Err("Invalid ray instance stream".into());
        }
        let world = (!origin.is_empty()).then(|| DMat4::from_cols_slice(origin));
        let mut out = Vec::new();
        out.try_reserve_exact(
            count
                .checked_mul(PLACEMENT)
                .ok_or("Ray placement size overflow")?,
        )
        .map_err(|_| "Ray placement stream too large")?;
        for (i, matrix) in transforms[..count].iter().enumerate() {
            let local = DMat4::from_cols_array(&matrix.map(f64::from));
            out.extend(world.map_or(local, |w| w * local).to_cols_array());
            out.extend(colors.get(i).unwrap_or(&[1.; 3]).map(f64::from));
        }
        Ok(out)
    }

    /// Draw range, admitted faces, RGBA flags, layer, alpha settings and
    /// terrain flag are constant for the whole material group.
    pub fn faces(
        settings: &[f64],
        positions: &[f32],
        indices: &[u32],
        uv: &[f32],
        colors: &[f32],
        normals: &[f32],
        placements: &[f64],
    ) -> Result<Vec<f32>, String> {
        let &[
            first,
            end,
            included,
            r,
            g,
            b,
            unlit,
            layer,
            test,
            transparent,
            opacity,
            sand,
        ] = settings
        else {
            return Err("Invalid ray material layout".into());
        };
        let (first, end, count) = (first as usize, end as usize, included as usize);
        let (placements, remainder) = placements.as_chunks::<PLACEMENT>();
        let expanded = !placements.is_empty();
        let positions = attributes::<3>(positions, 0)?;
        let size = if indices.is_empty() {
            positions.len()
        } else {
            indices.len()
        };
        if !remainder.is_empty()
            || first >= end
            || end > size
            || !(end - first).is_multiple_of(3)
            || count > ((end - first) / 3).saturating_mul(placements.len().max(1))
        {
            return Err("Invalid ray draw range".into());
        }
        let [cutoff, blend, smooth] = finish::sample(
            &[
                layer,
                test,
                transparent,
                opacity,
                sand,
                unlit,
                expanded.into(),
                (!normals.is_empty()).into(),
            ],
            ["alphaCutoff", "blendOpacity", "smoothNormal"],
        )?;
        let vertices = positions.len();
        let mut geometry = Geometry {
            positions,
            indices,
            uv: attributes(uv, vertices)?,
            colors: attributes(colors, vertices)?,
            normals: attributes(normals, vertices)?,
            codes: if smooth > 0. {
                vec![-1.; vertices]
            } else {
                Vec::new()
            },
        };
        let tint = Vec3::new(r as f32, g as f32, b as f32);
        let len = count.checked_mul(STRIDE).ok_or("Ray face size overflow")?;
        let mut out = Vec::new();
        out.try_reserve_exact(len)
            .map_err(|_| "Ray triangle stream too large")?;
        out.resize(len, 0.);
        let (triangles, _) = out.as_chunks_mut::<STRIDE>();
        let mut target = triangles.iter_mut();
        for i in 0..placements.len().max(1) {
            let placement = placements.get(i);
            let matrix = placement.map(|p| DMat4::from_cols_slice(p));
            let instance = placement.map_or(DVec3::ONE, |p| DVec3::from_slice(&p[16..]));
            for (offset, row) in (first..end).step_by(3).zip(target.by_ref()) {
                row[3] = cutoff as f32;
                row[7] = layer as f32;
                row[11] = sand as f32;
                row[15] = unlit as f32;
                row[23] = blend as f32;
                geometry.write(row, offset, matrix.as_ref(), tint, instance)?;
            }
            if target.len() == 0 {
                break;
            }
        }
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn validates_uploads_before_indexing_or_expanding_instances() {
        let material = [0., 3., 1., 1., 1., 1., 0., 0., 0., 0., 1., 0.];
        let faces = |index: &[u32], uv: &[f32], placements: &[f64]| {
            RayHierarchy::faces(&material, &[0.; 9], index, uv, &[], &[], placements)
        };
        assert!(faces(&[0, 1, 3], &[], &[]).is_err());
        assert!(faces(&[], &[0.; 4], &[]).is_err());
        assert!(faces(&[], &[], &[0.; 18]).is_err());
        assert!(RayHierarchy::placements(&[], &[0.; 16], &[], 2).is_err());
        assert!(RayHierarchy::placements(&[], &[0.; 16], &[0.; 2], 1).is_err());
        assert_eq!(faces(&[], &[], &[]).unwrap().len(), STRIDE);
    }

    #[test]
    fn shared_instances_preserve_small_motion_at_large_coordinates() {
        let origin = DMat4::from_translation(DVec3::new(1e9, 2., 3.)).to_cols_array();
        let local = DMat4::from_translation(DVec3::new(0.125, 1., -1.))
            .as_mat4()
            .to_cols_array();
        let data = RayHierarchy::placements(&origin, &local, &[0., 0.5, 1.], 1).unwrap();
        assert_eq!(&data[12..], &[1e9 + 0.125, 3., 2., 1., 0., 0.5, 1.]);
    }
}
