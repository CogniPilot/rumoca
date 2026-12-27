// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::{geometry, stl::Mesh};
use anyhow::{Context, Result, ensure};
use glam::{DMat3, DMat4, DVec3, Vec3};
use gltf::{Primitive, image::Source, mesh::Mode};
use std::collections::BTreeSet;

pub(crate) struct Texture {
    pub uv: Vec<[f32; 2]>,
    pub mime: String,
    pub image: Vec<u8>,
}

pub(crate) struct Surface {
    pub mesh: Mesh,
    pub color: Option<[f64; 4]>,
    pub texture: Option<Texture>,
}

impl Surface {
    pub(crate) fn plain(mesh: Mesh) -> Self {
        Self {
            mesh,
            color: None,
            texture: None,
        }
    }
}

fn normals(positions: &[[f32; 3]], faces: &[u32]) -> Vec<[f32; 3]> {
    let mut result = vec![Vec3::ZERO; positions.len()];
    for f in faces.as_chunks::<3>().0 {
        let [a, b, c] = f.map(|i| Vec3::from(positions[i as usize]));
        let normal = (b - a).cross(c - a);
        for &i in f {
            result[i as usize] += normal
        }
    }
    result
        .into_iter()
        .map(|n| n.try_normalize().unwrap_or(Vec3::Z).to_array())
        .collect()
}

fn texture(p: &Primitive<'_>, blob: &[u8], len: usize) -> Result<Option<Texture>> {
    let Some(info) = p.material().pbr_metallic_roughness().base_color_texture() else {
        return Ok(None);
    };
    let image = info.texture().source();
    let Source::View { view, mime_type } = image.source() else {
        anyhow::bail!("unresolved glTF image")
    };
    ensure!(
        matches!(mime_type, "image/png" | "image/jpeg"),
        "unsupported base color format"
    );
    let image = blob
        .get(view.offset()..)
        .and_then(|v| v.get(..view.length()))
        .context("short glTF image")?;
    let reader = p.reader(|_| Some(blob));
    let uv: Vec<_> = reader
        .read_tex_coords(info.tex_coord())
        .context("missing texture coordinates")?
        .into_f32()
        .collect();
    ensure!(
        uv.len() == len && uv.iter().flatten().all(|x| x.is_finite()),
        "invalid texture coordinates"
    );
    Ok(Some(Texture {
        uv,
        image: image.to_vec(),
        mime: mime_type.to_string(),
    }))
}

fn primitive(p: Primitive<'_>, transform: DMat4, blob: &[u8]) -> Result<Surface> {
    ensure!(p.mode() == Mode::Triangles, "expected a triangle mesh");
    let reader = p.reader(|_| Some(blob));
    let positions: Vec<_> = reader
        .read_positions()
        .context("missing positions")?
        .map(|v| {
            transform
                .transform_point3(Vec3::from(v).as_dvec3())
                .as_vec3()
                .to_array()
        })
        .collect();
    let mut indices: Vec<_> = match reader.read_indices() {
        Some(index) => index.into_u32().collect(),
        None => (0..u32::try_from(positions.len())?).collect(),
    };
    ensure!(
        indices.iter().all(|&i| (i as usize) < positions.len()),
        "index outside position array"
    );
    let r = DMat3::from_mat4(transform);
    ensure!(
        r.is_finite() && r.determinant() != 0.,
        "singular mesh transform"
    );
    if r.determinant() < 0. {
        for face in indices.as_chunks_mut::<3>().0 {
            face.swap(1, 2);
        }
    }
    let normal = r.inverse().transpose();
    let normals = if let Some(vertices) = reader.read_normals() {
        vertices
            .map(|v| {
                (normal * Vec3::from(v).as_dvec3())
                    .normalize()
                    .as_vec3()
                    .to_array()
            })
            .collect()
    } else {
        normals(&positions, &indices)
    };
    let material = p.material();
    let color = material.index().map(|_| {
        material
            .pbr_metallic_roughness()
            .base_color_factor()
            .map(f64::from)
    });
    let texture = texture(&p, blob, positions.len())?;
    let mesh = Mesh {
        positions,
        normals,
        indices,
    };
    geometry::validate(&mesh)?;
    Ok(Surface {
        mesh,
        color,
        texture,
    })
}

pub(crate) fn decode(bytes: &[u8], scale: DVec3) -> Result<Vec<Surface>> {
    let gltf = gltf::Gltf::from_slice(bytes)?;
    let blob = gltf.blob.as_deref().context("missing GLB payload")?;
    ensure!(gltf.buffers().len() == 1, "expected one embedded buffer");
    for view in gltf.views() {
        ensure!(
            view.offset() <= blob.len() && view.length() <= blob.len() - view.offset(),
            "short buffer view"
        );
    }
    let scene = gltf
        .default_scene()
        .or_else(|| gltf.scenes().next())
        .context("no mesh scene")?;
    let mut nodes = scene
        .nodes()
        .map(|n| (n, DMat4::from_scale(scale)))
        .collect::<Vec<_>>();
    let mut seen = BTreeSet::new();
    let mut result = Vec::new();
    while let Some((node, parent)) = nodes.pop() {
        ensure!(
            seen.insert(node.index()),
            "multiple parents or cycle in glTF hierarchy"
        );
        let local = DMat4::from_cols_array_2d(&node.transform().matrix().map(|v| v.map(f64::from)));
        let at = parent * local;
        if let Some(mesh) = node.mesh() {
            for part in mesh.primitives() {
                result.push(primitive(part, at, blob)?)
            }
        }
        nodes.extend(node.children().map(|n| (n, at)));
    }
    ensure!(!result.is_empty(), "no triangles in mesh scene");
    Ok(result)
}
