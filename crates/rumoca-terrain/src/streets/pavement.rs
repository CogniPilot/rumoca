//! Share vertices down a strip to smooth the changing ground slope. Keep
//! upright curb faces separate from their tops even at identical positions.
use super::{Line, Rgb};
use crate::mesh::{encode, push, view};
use crate::{materials::Finish, mesh::material};
use anyhow::Result;
use glam::{Vec2, Vec3};
use serde_json::{Value, json};
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Vertex {
    pub(crate) position: Vec3,
    pub(crate) normal: Vec3,
    color: [u8; 4],
}

type Key = ([u32; 3], [u8; 4], bool);

#[derive(Default)]
pub(crate) struct Batch {
    pub(crate) vertices: Vec<Vertex>,
    cache: BTreeMap<Key, u32>,
    pub(crate) indices: Vec<u32>,
}

impl Batch {
    fn footprint(&self, face: &[u32; 3]) -> [Vec2; 3] {
        face.map(|index| {
            let p = self.vertices[index as usize].position;
            Vec2::new(p.x, -p.z)
        })
    }

    pub(crate) fn tri(&mut self, rgb: [f32; 3], points: [[f32; 3]; 3]) {
        let [a, b, c] = points.map(|[x, y, z]| Vec3::new(x, z, -y));
        let Some(n) = (b - a).cross(c - a).try_normalize() else {
            return;
        };
        let [r, g, b8] = rgb.map(|c| (c * 255.).round() as u8);
        let color = [r, g, b8, 255];
        for position in [a, b, c] {
            let key = (
                position.to_array().map(f32::to_bits),
                color,
                n.y.abs() < 0.5,
            );
            let id = *self.cache.entry(key).or_insert_with(|| {
                let id = self.vertices.len() as u32;
                self.vertices.push(Vertex {
                    position,
                    normal: Vec3::ZERO,
                    color,
                });
                id
            });
            self.vertices[id as usize].normal += n;
            self.indices.push(id);
        }
    }

    pub(crate) fn strip(&mut self, color: Rgb, [a, b]: Line, [d, c]: Line) {
        self.tri(color, [a, b, c]);
        self.tri(color, [a, c, d]);
    }

    // Separate streams let the transport compressor see repeated normals,
    // colours and tangents without unrelated position bytes in between.
    fn attributes(&self, doc: &mut Value, bin: &mut Vec<u8>, textured: bool) -> Value {
        let count = self.vertices.len();
        let mut min = Vec3::splat(f32::INFINITY);
        let mut max = Vec3::splat(f32::NEG_INFINITY);
        let mut streams = [const { Vec::new() }; 5];
        for vertex in &self.vertices {
            min = min.min(vertex.position);
            max = max.max(vertex.position);
            let n = vertex.normal.normalize_or(Vec3::Y);
            streams[0].extend(
                vertex
                    .position
                    .to_array()
                    .into_iter()
                    .flat_map(f32::to_le_bytes),
            );
            streams[1].extend(n.to_array().into_iter().flat_map(f32::to_le_bytes));
            streams[2].extend(vertex.color);
            if textured {
                let [u, v, x, y, z, w] = texcoords(vertex.position, n);
                streams[3].extend([u, v].into_iter().flat_map(f32::to_le_bytes));
                streams[4].extend([x, y, z, w].into_iter().flat_map(f32::to_le_bytes));
            }
        }
        let mut attrs = json!({});
        let fields = [
            ("POSITION", "VEC3"),
            ("NORMAL", "VEC3"),
            ("COLOR_0", "VEC4"),
            ("TEXCOORD_0", "VEC2"),
            ("TANGENT", "VEC4"),
        ];
        for ((key, ty), bytes) in fields.into_iter().zip(streams) {
            if bytes.is_empty() {
                continue;
            }
            let vb = view(doc, bin, &bytes, json!({"target":34962}));
            let mut attr = json!({"bufferView":vb,"componentType":5126,"count":count,"type":ty});
            if key == "POSITION" {
                attr["min"] = json!(min.to_array());
                attr["max"] = json!(max.to_array());
            } else if key == "COLOR_0" {
                attr["componentType"] = json!(5121);
                attr["normalized"] = json!(true);
            }
            attrs[key] = json!(push(doc, "accessors", attr));
        }
        attrs
    }

    fn append(
        self,
        doc: &mut Value,
        bin: &mut Vec<u8>,
        finish: Option<Finish>,
        maps: Option<&[String; 3]>,
    ) {
        if self.vertices.is_empty() {
            return;
        }
        let attrs = self.attributes(doc, bin, finish.is_some());
        let index_count = self.indices.len();
        // The all-ones value is reserved for primitive restart in glTF.
        let (kind, data): (u32, Vec<u8>) = if self.vertices.len() <= u16::MAX as usize {
            (
                5123,
                self.indices
                    .into_iter()
                    .flat_map(|i| (i as u16).to_le_bytes())
                    .collect(),
            )
        } else {
            (
                5125,
                self.indices
                    .into_iter()
                    .flat_map(u32::to_le_bytes)
                    .collect(),
            )
        };
        let ib = view(doc, bin, &data, json!({"target":34963}));
        let idx = push(
            doc,
            "accessors",
            json!({"bufferView":ib,"componentType":kind,"type":"SCALAR","count":index_count}),
        );
        let appearance = match (finish, maps) {
            (Some(kind), Some(files)) => {
                let textures = files.each_ref().map(|uri| {
                    let image = push(doc, "images", json!({"uri":uri}));
                    push(doc, "textures", json!({"source":image}))
                });
                crate::mesh::mapped_material(kind, textures)
            }
            (Some(kind), None) => material(doc, bin, kind),
            (None, _) => {
                json!({"name":"Fixtures and paint","pbrMetallicRoughness":{"metallicFactor":0,"roughnessFactor":0.88}})
            }
        };
        let id = push(doc, "materials", appearance);
        push(
            &mut doc["meshes"][0],
            "primitives",
            json!({"attributes":attrs,"indices":idx,"material":id}),
        );
    }
}

// At fixed V (world Z), follow the surface east in +U. On a horizontal
// surface the normal is +Y, so a negative tangent handedness gives +Z.
fn texcoords(p: Vec3, n: Vec3) -> [f32; 6] {
    let t = Vec3::new(n.y, -n.x, 0.).normalize_or(Vec3::X);
    [p.x / 3., p.z / 3., t.x, t.y, t.z, -1.]
}

#[derive(Default)]
pub(crate) struct Pavement {
    pub(crate) stair_boxes: Vec<[f32; 7]>,
    pub(crate) asphalt: Batch,
    pub(crate) concrete: Batch,
    pub(crate) plain: Batch,
}
impl Pavement {
    #[cfg(terrain_survey)]
    pub(crate) fn ground_triangle(
        &mut self,
        finish: Option<Finish>,
        rgb: Rgb,
        points: [[f32; 3]; 3],
    ) {
        let batch = match finish {
            Some(Finish::Asphalt) => &mut self.asphalt,
            Some(Finish::Concrete) => &mut self.concrete,
            _ => &mut self.plain,
        };
        batch.tri(rgb, points);
    }

    // Return the same triangles sent to glTF in survey east/north coordinates.
    pub(crate) fn footprints(&self) -> impl Iterator<Item = [Vec2; 3]> {
        [&self.asphalt, &self.concrete, &self.plain]
            .into_iter()
            .flat_map(|batch| {
                batch
                    .indices
                    .as_chunks::<3>()
                    .0
                    .iter()
                    .map(|face| batch.footprint(face))
            })
    }

    pub(crate) fn tri(&mut self, rgb: Rgb, points: [[f32; 3]; 3]) {
        self.plain.tri(rgb, points);
    }

    #[cfg(terrain_survey)]
    pub(crate) fn glb(self) -> Result<Vec<u8>> {
        self.encode(None)
    }

    pub(crate) fn ground_glb(self, name: &str) -> Result<Vec<u8>> {
        let (mut doc, bin) = self.document(None);
        doc["nodes"][0]["name"] = json!(name);
        for material in doc["materials"].as_array_mut().into_iter().flatten() {
            material["extras"]["castsShadow"] = json!(false);
        }
        encode(&mut doc, &bin)
    }

    #[cfg(terrain_survey)]
    pub(crate) fn encode(self, shared: Option<&[[String; 3]; 2]>) -> Result<Vec<u8>> {
        let (mut doc, bin) = self.document(shared);
        encode(&mut doc, &bin)
    }

    fn document(self, shared: Option<&[[String; 3]; 2]>) -> (Value, Vec<u8>) {
        let mut doc = json!({
            "asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[0]}],
            "nodes":[{"mesh":0,"name":"Estimated street surfaces"}],
            "meshes":[{"primitives":[]}]
        });
        let mut bin = Vec::new();
        if !self.stair_boxes.is_empty() {
            doc["scenes"][0]["extras"]["stairBoxes"] = json!(self.stair_boxes);
        }
        self.asphalt.append(
            &mut doc,
            &mut bin,
            Some(Finish::Asphalt),
            shared.map(|s| &s[0]),
        );
        self.concrete.append(
            &mut doc,
            &mut bin,
            Some(Finish::Concrete),
            shared.map(|s| &s[1]),
        );
        self.plain.append(&mut doc, &mut bin, None, None);
        (doc, bin)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn triangles_share_flat_vertices_but_not_curb_normals() {
        let mut mesh = Batch::default();
        let color = [0.3; 3];
        let [a, b, c, d] = [Vec3::ZERO, Vec3::X, Vec3::X + Vec3::Y, Vec3::Y].map(|p| p.to_array());
        mesh.tri(color, [a, b, c]);
        mesh.tri(color, [a, c, d]);
        assert_eq!(mesh.vertices.len(), 4);
        assert!(
            mesh.vertices
                .iter()
                .all(|v| v.normal.normalize() == Vec3::Y)
        );
        mesh.tri(color, [a, b, Vec3::Z.to_array()]);
        assert_eq!(mesh.vertices.len(), 7);
    }

    #[test]
    fn drape_preserves_world_texel_phase_and_tangent_handedness() {
        let n = Vec3::new(-0.2, 1., 0.4).normalize();
        let [u, v, x, y, z, w] = texcoords(Vec3::new(6., 214., -12.), n);
        assert_eq!([u, v], [2., -4.]);
        let t = Vec3::new(x, y, z);
        assert!(n.dot(t).abs() < 1e-6);
        assert!(t.x > 0. && (n.cross(t) * w).z > 0.);
    }
}
