//! Normals for glTF primitives and updated geometry without an authored normal.
use glam::Vec3;
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = vertexNormals))]
pub fn vertex_normals(vertices: &[f32], indices: &[u32]) -> Result<Vec<f32>, String> {
    let mut normals = vec![0.; vertices.len()];
    write_vertex_normals(vertices, indices, &mut normals)?;
    Ok(normals)
}

pub(super) fn write_vertex_normals(
    vertices: &[f32],
    indices: &[u32],
    normals: &mut [f32],
) -> Result<(), String> {
    let n = vertices.len() / 3;
    let size = if indices.is_empty() { n } else { indices.len() };
    if !size.is_multiple_of(3)
        || !vertices.len().is_multiple_of(3)
        || vertices.len() != normals.len()
    {
        return Err("Expected triangles of XYZ positions".into());
    }
    normals.fill(0.);
    let position = |i| Vec3::from_slice(&vertices[i * 3..]);
    for tri in (0..size).step_by(3) {
        let [a, b, c] =
            [tri, tri + 1, tri + 2].map(|i| indices.get(i).map_or(i, |&value| value as usize));
        if a.max(b).max(c) >= n {
            return Err("Triangle index exceeds the vertex count".into());
        }
        let normal = (position(b) - position(a)).cross(position(c) - position(a));
        for index in [a, b, c] {
            let v = &mut normals[3 * index..];
            (Vec3::from_slice(v) + normal).write_to_slice(v);
        }
    }
    for v in normals.chunks_exact_mut(3) {
        Vec3::from_slice(v).normalize_or_zero().write_to_slice(v);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    #[test]
    fn vertex_normal_uses_winding_and_checks_indices() {
        let xyz = [0., 0., 0., 1., 0., 0., 0., 1., 0.];
        assert_eq!(super::vertex_normals(&xyz, &[]).unwrap()[2], 1.);
        assert_eq!(super::vertex_normals(&xyz, &[2, 1, 0]).unwrap()[2], -1.);
        assert!(super::vertex_normals(&xyz, &[1, 2, 3]).is_err());
    }
}
