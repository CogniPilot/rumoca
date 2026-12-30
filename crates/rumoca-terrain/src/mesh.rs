//! GLB with metre-scaled UVs and tangent-space PBR maps on the nearest LOD.
pub(crate) mod rooms;
use crate::materials::{self, Finish};
use std::sync::OnceLock;

use serde_json::{Value, json};

type Triple = [f32; 3];
const STRIDE: usize = 28; // Two float3s and one normalized RGBA8 vertex colour.

#[derive(Default)]
pub struct Mesh {
    pub(crate) interiors: crate::interiors::Scene,
    pub(crate) houses: Vec<crate::geometry::House>,
    pub(crate) garages: crate::geometry::garage::Scene,
    solid: Batch,
    finish: Option<Finish>,
    facades: Batch,
    grid: Vec<u8>,
    glass: Batch,
    clear: Batch,
    textured: bool,
    brick: Batch,
    shingles: Batch,
    metal: Batch,
}

#[derive(Default)]
pub(crate) struct Batch {
    vertices: Vec<u8>,
    along: Option<[f32; 2]>,
    min: Triple,
    max: Triple,
}

fn normal([a, b, c]: [Triple; 3]) -> Option<Triple> {
    let [x, y, z] = [b[0] - a[0], b[1] - a[1], b[2] - a[2]];
    let [u, v, w] = [c[0] - a[0], c[1] - a[1], c[2] - a[2]];
    let n = [y * w - z * v, z * u - x * w, x * v - y * u];
    let len = n.iter().map(|x| x * x).sum::<f32>().sqrt();
    (len > 0.).then(|| n.map(|v| v / len))
}

fn tangent(n: Triple) -> [f32; 4] {
    let l = crate::geometry::planar_length(n[0], n[2]);
    if l < 1e-4 {
        [1., 0., 0., -1.]
    } else {
        [n[2] / l, 0., -n[0] / l, -1.]
    }
}

// Project onto the eave direction and downslope in glTF Y-up coordinates.
// All triangles on the same plane use a common origin and repeat every 3 m.
fn texture_vertex(n: Triple, p: Triple, bytes: &mut Vec<u8>) {
    let [x, _, z, w] = tangent(n);
    let u = x * p[0] + z * p[2];
    let v = -z * n[1] * p[0] + (z * n[0] - x * n[2]) * p[1] + x * n[1] * p[2];
    for value in [u / 3., v / 3., x, 0., z, w] {
        bytes.extend_from_slice(&value.to_le_bytes());
    }
}

pub(crate) fn push(doc: &mut Value, key: &str, value: Value) -> usize {
    let items = doc
        .as_object_mut()
        .unwrap()
        .entry(key)
        .or_insert_with(|| json!([]))
        .as_array_mut()
        .unwrap();
    items.push(value);
    items.len() - 1
}

pub(crate) fn view(doc: &mut Value, bin: &mut Vec<u8>, bytes: &[u8], mut desc: Value) -> usize {
    desc["buffer"] = json!(0);
    desc["byteOffset"] = json!(bin.len());
    desc["byteLength"] = json!(bytes.len());
    bin.extend_from_slice(bytes);
    bin.resize(bin.len().next_multiple_of(4), 0);
    push(doc, "bufferViews", desc)
}

fn texture(doc: &mut Value, bin: &mut Vec<u8>, bytes: &[u8]) -> usize {
    let view = view(doc, bin, bytes, json!({}));
    let image = push(
        doc,
        "images",
        json!({"bufferView":view,"mimeType":"image/png"}),
    );
    push(doc, "textures", json!({"source":image}))
}

pub(crate) fn finish_maps(finish: Finish) -> &'static [Vec<u8>; 3] {
    static MAPS: [OnceLock<[Vec<u8>; 3]>; Finish::COUNT] =
        [const { OnceLock::new() }; Finish::COUNT];
    MAPS[finish as usize].get_or_init(|| materials::maps(finish))
}

pub(crate) fn material(doc: &mut Value, bin: &mut Vec<u8>, finish: Finish) -> Value {
    let images = finish_maps(finish)
        .each_ref()
        .map(|bytes| texture(doc, bin, bytes));
    mapped_material(finish, images)
}

pub(crate) fn mapped_material(finish: Finish, [color, normal, rough]: [usize; 3]) -> Value {
    json!({"name":format!("{finish:?}"),"normalTexture":{"index":normal},
         "pbrMetallicRoughness":{"baseColorTexture":{"index":color},
         "metallicRoughnessTexture":{"index":rough},"metallicFactor":1,"roughnessFactor":1}})
}

impl Batch {
    fn tri(&mut self, color: Triple, points: [Triple; 3], textured: bool) {
        self.rgba([color[0], color[1], color[2], 1.], points, textured);
    }

    fn rgba(&mut self, color: [f32; 4], points: [Triple; 3], textured: bool) {
        self.vertices_rgba([color; 3], points, textured)
    }

    pub(crate) fn vertices_rgba(
        &mut self,
        colors: [[f32; 4]; 3],
        points: [Triple; 3],
        textured: bool,
    ) {
        let points = points.map(|[east, north, up]| [east, up, -north]);
        let Some(n) = normal(points) else {
            return;
        };
        if self.vertices.is_empty() {
            self.min = points[0];
            self.max = points[0];
        }
        for (point, color) in points.into_iter().zip(colors) {
            let rgba = color.map(|v| (v.clamp(0., 1.) * 255.).round() as u8);
            for (i, v) in point.into_iter().enumerate() {
                self.min[i] = self.min[i].min(v);
                self.max[i] = self.max[i].max(v);
                self.vertices.extend_from_slice(&v.to_le_bytes());
            }
            for v in n {
                self.vertices.extend_from_slice(&v.to_le_bytes());
            }
            self.vertices.extend_from_slice(&rgba);
            if textured {
                if let Some([east, north]) = self.along.filter(|_| n[1].abs() > 0.85) {
                    let p = glam::Vec3::from_array(point);
                    let dir = glam::Vec3::new(east, 0., -north);
                    let normal = glam::Vec3::from_array(n);
                    let t = (dir - normal * dir.dot(normal)).normalize();
                    let v = p.x * north + p.z * east;
                    for value in [p.dot(dir) / 3., v / 3., t.x, t.y, t.z, -n[1].signum()] {
                        self.vertices.extend_from_slice(&value.to_le_bytes());
                    }
                } else {
                    texture_vertex(n, point, &mut self.vertices);
                }
            }
        }
    }

    pub(crate) fn append(
        &self,
        doc: &mut Value,
        bin: &mut Vec<u8>,
        finish: Option<Finish>,
        name: &str,
        roughness: f64,
    ) {
        if self.vertices.is_empty() {
            return;
        }
        let stride = if finish.is_some() {
            STRIDE + 24
        } else {
            STRIDE
        };
        let count = self.vertices.len() / stride;
        let view = push(
            doc,
            "bufferViews",
            json!({"buffer":0,"byteOffset":bin.len(),"byteLength":self.vertices.len(),
            "byteStride":stride,"target":34962}),
        );
        bin.extend_from_slice(&self.vertices);
        let mut attrs = json!({});
        for (key, offset, ty) in [
            ("POSITION", 0, "VEC3"),
            ("NORMAL", 12, "VEC3"),
            ("COLOR_0", 24, "VEC4"),
            ("TEXCOORD_0", 28, "VEC2"),
            ("TANGENT", 36, "VEC4"),
        ] {
            if offset >= stride {
                break;
            }
            let mut accessor = json!({"bufferView":view,"byteOffset":offset,"componentType":5126,"count":count,"type":ty});
            if key == "POSITION" {
                accessor["min"] = json!(self.min);
                accessor["max"] = json!(self.max);
            }
            if key == "COLOR_0" {
                accessor["componentType"] = json!(5121);
                accessor["normalized"] = json!(true);
            }
            attrs[key] = json!(push(doc, "accessors", accessor));
        }
        let mat = if let Some(kind) = finish {
            let mut mat = material(doc, bin, kind);
            if !name.is_empty() {
                mat["name"] = json!(name);
            }
            mat
        } else {
            json!({"name":name,"pbrMetallicRoughness":{"metallicFactor":0,"roughnessFactor":roughness}})
        };
        let id = push(doc, "materials", mat);
        push(
            &mut doc["meshes"][0],
            "primitives",
            json!({"attributes":attrs,"material":id}),
        );
    }
}

impl Mesh {
    #[cfg(terrain_survey)]
    pub(crate) fn finished(finish: Finish) -> Self {
        Self {
            finish: Some(finish),
            ..Self::default()
        }
    }

    #[cfg(terrain_survey)]
    pub(crate) fn oriented(finish: Finish, axis: [f32; 2]) -> Self {
        let mut mesh = Self::finished(finish);
        mesh.solid.along = Some(axis);
        mesh
    }

    #[cfg(terrain_survey)]
    pub(crate) fn texture_axis(&mut self, along: [f32; 2]) {
        self.solid.along = Some(along);
    }

    pub fn detailed() -> Self {
        Self {
            textured: true,
            ..Default::default()
        }
    }

    pub(crate) fn set_detail(&mut self, enabled: bool) {
        self.textured = enabled;
    }

    pub(crate) fn vertex_bytes(&self) -> usize {
        [
            &self.solid,
            &self.brick,
            &self.shingles,
            &self.metal,
            &self.clear,
            &self.glass,
            &self.facades,
            &self.garages.concrete,
            &self.garages.distant,
            &self.garages.paint,
            &self.garages.lamps,
        ]
        .into_iter()
        .map(|batch| batch.vertices.len())
        .sum::<usize>()
            + self.grid.len()
    }

    pub(crate) fn facade(&mut self, color: Triple, points: [Triple; 3], grid: [[f32; 2]; 3]) {
        let start = self.facades.vertices.len();
        self.facades.tri(color, points, false);
        if self.facades.vertices.len() != start {
            self.grid
                .extend(grid.into_iter().flatten().flat_map(f32::to_le_bytes));
        }
    }

    fn append_facades(&self, doc: &mut Value, bin: &mut Vec<u8>) {
        if self.grid.is_empty() {
            return;
        }
        self.facades.append(doc, bin, None, "Exterior", 0.82);
        let view = view(doc, bin, &self.grid, json!({"target":34962}));
        let uv = push(
            doc,
            "accessors",
            json!({"bufferView":view, "count":self.grid.len()/8, "type":"VEC2","componentType":5126}),
        );
        let part = doc["meshes"][0]["primitives"]
            .as_array_mut()
            .unwrap()
            .last_mut()
            .unwrap();
        part["attributes"]["TEXCOORD_0"] = json!(uv);
        let id = part["material"].as_u64().unwrap() as usize;
        doc["materials"][id]["extras"]["facadeGrid"] = json!(true);
    }

    pub fn wall(&mut self, color: Triple, points: [Triple; 3]) {
        if self.textured {
            self.brick.tri(color, points, true);
        } else {
            self.tri(color, points);
        }
    }

    pub(crate) fn sheet(&mut self, color: Triple, points: [Triple; 3]) {
        if self.textured {
            self.metal.tri(color, points, true);
        } else {
            self.tri(color, points);
        }
    }

    pub fn roof(&mut self, color: Triple, points: [Triple; 3]) {
        if !self.textured {
            return self.tri(color, points);
        }
        let batch = if normal(points).is_some_and(|n| n[2].abs() < 0.995) {
            &mut self.shingles
        } else {
            &mut self.metal
        };
        batch.tri(color, points, true);
    }

    /// Counterclockwise triangle in local east, north, up metres and linear RGB.
    pub fn tri(&mut self, color: Triple, points: [Triple; 3]) {
        self.solid.tri(color, points, self.finish.is_some());
    }

    pub(crate) fn glass(&mut self, color: Triple, points: [Triple; 3]) {
        self.glass.tri(color, points, false);
    }

    pub(crate) fn pane(&mut self, rgba: [f32; 4], points: [Triple; 3]) {
        self.clear.rgba(rgba, points, false);
    }

    pub(crate) fn append_solid(&self, doc: &mut Value, bin: &mut Vec<u8>, name: &str) {
        self.solid.append(doc, bin, self.finish, name, 0.82);
    }

    #[cfg(terrain_survey)]
    pub fn glb(&self) -> Vec<u8> {
        self.named_glb("Exterior")
    }

    #[cfg(terrain_survey)]
    pub(crate) fn named_glb(&self, name: &str) -> Vec<u8> {
        self.encode_glb(name, None).expect("building tile fits GLB")
    }

    pub(crate) fn district_glb(&self, near: bool) -> anyhow::Result<Vec<u8>> {
        self.encode_glb("Exterior", Some(near))
    }

    fn encode_glb(&self, name: &str, windows: Option<bool>) -> anyhow::Result<Vec<u8>> {
        let mut bin = Vec::new();
        let mut doc =
            json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}],"meshes":[{"primitives":[]}]});
        if !self.houses.is_empty() {
            doc["extras"]["houses"] = json!(self.houses);
        }
        self.append_solid(&mut doc, &mut bin, name);
        self.append_facades(&mut doc, &mut bin);
        self.garages.append(&mut doc, &mut bin);
        self.glass.append(&mut doc, &mut bin, None, "Glazing", 0.18);
        if let Some(near) = windows {
            rooms::annotate(&mut doc, &mut bin, "image/png", || rooms::texture(near))?;
        }
        if !self.clear.vertices.is_empty() {
            self.clear
                .append(&mut doc, &mut bin, None, "Window glass", 0.13);
            let pane = doc["materials"].as_array_mut().unwrap().last_mut().unwrap();
            pane["alphaMode"] = json!("BLEND");
            pane["doubleSided"] = json!(true);
        }
        self.brick
            .append(&mut doc, &mut bin, Some(Finish::Brick), "", 1.);
        self.shingles
            .append(&mut doc, &mut bin, Some(Finish::Shingles), "", 1.);
        self.metal
            .append(&mut doc, &mut bin, Some(Finish::Metal), "", 1.);
        let bytes = bin.len();
        if bytes == 0 {
            doc.as_object_mut().unwrap().remove("meshes");
        } else {
            doc["scenes"][0]["nodes"] = json!([0]);
            doc["nodes"] = json!([{"mesh":0}]);
            self.interiors.append(&mut doc, &mut bin, &self.houses)?;
        }
        encode(&mut doc, &bin)
    }
}

pub(crate) fn encode(doc: &mut Value, bin: &[u8]) -> anyhow::Result<Vec<u8>> {
    if let Some(materials) = doc.get_mut("materials").and_then(Value::as_array_mut) {
        for mat in materials {
            let flat = matches!(
                mat["name"].as_str(),
                Some(
                    "Ground"
                        | "Lawn"
                        | "Pale paving"
                        | "Dark paving"
                        | "Residential approaches"
                        | "Asphalt"
                        | "Contact"
                        | "Pitch"
                        | "Parking paint"
                        | "Wabash"
                        | "Window glass"
                )
            );
            let extras = &mut mat["extras"];
            if !extras["castsShadow"].is_boolean() {
                extras["castsShadow"] = json!(!flat);
            }
            if !extras["receivesShadow"].is_boolean() {
                extras["receivesShadow"] = json!(true);
            }
        }
    }
    let bytes = bin.len();
    if bytes != 0 {
        doc["buffers"] = json!([{"byteLength":bytes}]);
    }
    // Native viewers can enable serde_json's preserve_order feature through
    // another dependency. Keep the GLB header identical across feature graphs.
    doc.sort_all_objects();
    let mut header = serde_json::to_vec(doc)?;
    header.resize(header.len().next_multiple_of(4), b' ');
    let size = 20 + header.len() + if bytes == 0 { 0 } else { 8 + bytes };
    let length = u32::try_from(size)?;
    let mut file = Vec::with_capacity(size);
    file.extend_from_slice(b"glTF");
    file.extend_from_slice(&2u32.to_le_bytes());
    file.extend_from_slice(&length.to_le_bytes());
    file.extend_from_slice(&(header.len() as u32).to_le_bytes());
    file.extend_from_slice(b"JSON");
    file.extend_from_slice(&header);
    if bytes != 0 {
        file.extend_from_slice(&(bytes as u32).to_le_bytes());
        file.extend_from_slice(b"BIN\0");
        file.extend_from_slice(bin);
    }
    Ok(file)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn chunks(bytes: &[u8]) -> (Value, &[u8]) {
        let word = |i| u32::from_le_bytes(bytes[i..i + 4].try_into().unwrap()) as usize;
        assert_eq!(&bytes[..4], b"glTF");
        assert_eq!(word(4), 2);
        assert_eq!(word(8), bytes.len());
        assert_eq!(&bytes[16..20], b"JSON");
        let end = 20 + word(12);
        assert_eq!(end % 4, 0);
        let doc: Value = serde_json::from_slice(&bytes[20..end]).unwrap();
        if end == bytes.len() {
            return (doc, &[]);
        }
        assert_eq!(&bytes[end + 4..end + 8], b"BIN\0");
        let data = &bytes[end + 8..];
        assert_eq!(word(end), data.len());
        assert_eq!(doc["buffers"][0]["byteLength"], data.len());
        (doc, data)
    }

    #[test]
    fn both_district_levels_share_the_same_window_keys_and_leave_real_glass_clear() {
        let mut mesh = Mesh::default();
        let [a, b, c, d] = [[3., 5., 4.], [4., 5., 4.], [4., 5., 6.], [3., 5., 6.]];
        for tri in [[a, b, c], [a, c, d]] {
            mesh.glass([0.1; 3], tri);
            mesh.pane([0.2; 4], tri);
        }
        for near in [true, false] {
            let bytes = mesh.district_glb(near).unwrap();
            let (doc, data) = chunks(&bytes);
            let panes = &doc["materials"][0];
            assert_eq!(panes["extras"]["closedWindow"], true);
            assert_eq!(panes["extras"]["roomAnchor"], true);
            assert_eq!(panes["emissiveTexture"]["index"], 0);
            let attr = &doc["meshes"][0]["primitives"][0]["attributes"];
            assert!(attr["TEXCOORD_0"].is_number());
            let id = attr["_ROOM_ANCHOR"].as_u64().unwrap() as usize;
            let accessor = &doc["accessors"][id];
            assert_eq!(accessor["count"], 6);
            let view = &doc["bufferViews"][accessor["bufferView"].as_u64().unwrap() as usize];
            let start = view["byteOffset"].as_u64().unwrap() as usize;
            let corner = [3_f32, 4., -5.].map(f32::to_le_bytes);
            assert_eq!(&data[start..start + 72], corner.as_flattened().repeat(6));
            let real = &doc["materials"][1];
            assert_eq!(real["alphaMode"], "BLEND");
            assert!(real["extras"]["closedWindow"].is_null());
            let image = image::load_from_memory(rooms::texture(near).unwrap()).unwrap();
            assert_eq!(image.width(), if near { 128 } else { 1 });
        }
    }

    #[test]
    fn y_up_normals_colours_and_bounds_survive_export() {
        let mut mesh = Mesh::default();
        let tri = [[2., 1., 3.], [4., 1., 3.], [2., 4., 3.]];
        mesh.tri([1., 0.5, 0.], tri);
        mesh.glass([0.1; 3], tri);
        let file = mesh.glb();
        let (doc, data) = chunks(&file);
        assert_eq!(data.len(), 6 * STRIDE);
        assert_eq!(doc["bufferViews"][1]["byteOffset"], 3 * STRIDE);
        assert_eq!(doc["accessors"][0]["min"], json!([2., 3., -4.]));
        assert_eq!(doc["accessors"][0]["max"], json!([4., 3., -1.]));
        assert_eq!(doc["accessors"][2]["normalized"], true);
        assert_eq!(
            doc["meshes"][0]["primitives"][1]["attributes"]["COLOR_0"],
            5
        );
        let xyz = data[..24]
            .as_chunks::<4>()
            .0
            .iter()
            .map(|&v| f32::from_le_bytes(v))
            .collect::<Vec<_>>();
        assert_eq!(xyz, [2., 3., -1., 0., 1., 0.]);
        assert_eq!(&data[24..28], &[255, 128, 0, 255]);
    }

    #[test]
    fn slopes_and_walls_embed_tangent_space_maps() {
        let mut mesh = Mesh::detailed();
        mesh.wall([0.5; 3], [[0., 0., 0.], [3., 0., 0.], [3., 0., 3.]]);
        mesh.roof([0.8; 3], [[0., 0., 3.], [3., 0., 3.], [3., 3., 4.]]);
        let file = mesh.glb();
        let (doc, data) = chunks(&file);
        assert_eq!(doc["images"].as_array().unwrap().len(), 6);
        assert_eq!(doc["materials"][1]["name"], "Shingles");
        for p in doc["meshes"][0]["primitives"].as_array().unwrap() {
            assert!(p["attributes"]["TEXCOORD_0"].is_number());
            assert!(p["attributes"]["TANGENT"].is_number());
        }
        for img in doc["images"].as_array().unwrap() {
            let view = &doc["bufferViews"][img["bufferView"].as_u64().unwrap() as usize];
            let start = view["byteOffset"].as_u64().unwrap() as usize;
            assert_eq!(start % 4, 0);
            assert_eq!(&data[start..start + 4], b"\x89PNG");
        }
    }

    #[test]
    fn empty_tile_does_not_emit_invalid_zero_length_buffers() {
        let mut mesh = Mesh::default();
        mesh.tri([0.; 3], [[0.; 3]; 3]);
        let bytes = mesh.glb();
        let (doc, data) = chunks(&bytes);
        assert!(data.is_empty() && doc.get("buffers").is_none());
        assert!(doc.get("materials").is_none());
    }
}
