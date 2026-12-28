// SPDX-License-Identifier: Apache-2.0
use crate::{scene_mesh::Texture, stl::Mesh};
use anyhow::{Result, ensure};
use serde_json::{Value, json};

#[derive(Default)]
pub struct Glb {
    pub nodes: Vec<Value>,
    materials: Vec<Value>,
    images: Vec<Value>,
    textures: Vec<Value>,
    meshes: Vec<Value>,
    accessors: Vec<Value>,
    views: Vec<Value>,
    data: Vec<u8>,
}

fn align(data: &mut Vec<u8>, padding: u8) {
    data.resize(data.len().next_multiple_of(4), padding);
}

impl Glb {
    fn accessor(
        &mut self,
        raw: impl IntoIterator<Item = u8>,
        kind: &str,
        count: usize,
        component: u32,
    ) -> usize {
        let index = self.accessors.len();
        let view = self.views.len();
        let offset = self.data.len();
        self.data.extend(raw);
        self.views
            .push(json!({"buffer":0,"byteOffset":offset,"byteLength":self.data.len()-offset}));
        self.accessors
            .push(json!({"bufferView":view,"type":kind,"count":count,"componentType":component}));
        align(&mut self.data, 0);
        index
    }

    fn vec3(&mut self, values: &[[f32; 3]]) -> usize {
        self.accessor(
            values.iter().flatten().flat_map(|x| x.to_le_bytes()),
            "VEC3",
            values.len(),
            5126,
        )
    }

    fn material(&mut self, rgba: [f64; 4], texture: Option<&Texture>) -> usize {
        let mut mat = json!({"pbrMetallicRoughness":{"baseColorFactor":rgba,"metallicFactor":0.12,"roughnessFactor":0.55}});
        if let Some(texture) = texture {
            let i = self.images.len();
            let offset = self.data.len();
            self.data.extend_from_slice(&texture.image);
            self.images
                .push(json!({"bufferView":self.views.len(),"mimeType":texture.mime}));
            self.textures.push(json!({"source":i}));
            self.views
                .push(json!({"buffer":0,"byteOffset":offset,"byteLength":texture.image.len()}));
            align(&mut self.data, 0);
            mat["pbrMetallicRoughness"]["baseColorTexture"] = json!({"index":i});
        }
        if rgba[3] < 1. {
            mat["alphaMode"] = json!("BLEND");
        }
        if let Some(i) = self.materials.iter().position(|m| m == &mat) {
            return i;
        }
        self.materials.push(mat);
        self.materials.len() - 1
    }

    pub fn mesh(&mut self, name: &str, mesh: &Mesh, color: [f64; 4]) -> usize {
        self.textured_mesh(name, mesh, color, None)
    }
    pub(crate) fn textured_mesh(
        &mut self,
        name: &str,
        mesh: &Mesh,
        color: [f64; 4],
        texture: Option<&Texture>,
    ) -> usize {
        let pos = self.vec3(&mesh.positions);
        let mut lo = mesh.positions[0];
        let mut hi = lo;
        for p in &mesh.positions {
            for i in 0..3 {
                lo[i] = lo[i].min(p[i]);
                hi[i] = hi[i].max(p[i]);
            }
        }
        self.accessors[pos]["min"] = json!(lo);
        self.accessors[pos]["max"] = json!(hi);
        let normal = self.vec3(&mesh.normals);
        let index = if mesh.positions.len() <= 65535 {
            self.accessor(
                mesh.indices.iter().flat_map(|&x| (x as u16).to_le_bytes()),
                "SCALAR",
                mesh.indices.len(),
                5123,
            )
        } else {
            self.accessor(
                mesh.indices.iter().flat_map(|x| x.to_le_bytes()),
                "SCALAR",
                mesh.indices.len(),
                5125,
            )
        };
        let material = self.material(color, texture);
        let mut attributes = json!({"POSITION":pos,"NORMAL":normal});
        if let Some(t) = texture {
            let uv = self.accessor(
                t.uv.iter().flatten().flat_map(|x| x.to_le_bytes()),
                "VEC2",
                t.uv.len(),
                5126,
            );
            attributes["TEXCOORD_0"] = json!(uv);
        }
        self.meshes
            .push(json!({"name":name,"primitives":[{"attributes":attributes,
            "indices":index,"material":material}]}));
        self.meshes.len() - 1
    }

    pub fn finish(self) -> Result<Vec<u8>> {
        ensure!(!self.meshes.is_empty(), "no visual meshes to export");
        let mut asset = json!({
            "asset":{"version":"2.0","generator":"rumoca-import-robot"},
            "scene":0,"scenes":[{"nodes":[0]}],"nodes":self.nodes,
            "meshes":self.meshes,"materials":self.materials,
            "buffers":[{"byteLength":self.data.len()}],"bufferViews":self.views,
            "accessors":self.accessors
        });
        if !self.images.is_empty() {
            asset["images"] = json!(self.images);
            asset["textures"] = json!(self.textures);
        }
        let mut json = serde_json::to_vec(&asset)?;
        align(&mut json, b' ');
        let size = u32::try_from(28u64 + json.len() as u64 + self.data.len() as u64)?;
        let mut file = b"glTF".to_vec();
        file.extend(2u32.to_le_bytes());
        file.extend(size.to_le_bytes());
        for (tag, chunk) in [(b"JSON", &json), (b"BIN\0", &self.data)] {
            file.extend((chunk.len() as u32).to_le_bytes());
            file.extend(tag);
            file.extend(chunk);
        }
        Ok(file)
    }
}
