use glam::Vec3;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs,
    io::{self, Write},
    path::Path,
};

pub(super) type Point = [f32; 3];
#[derive(Default)]
pub(super) struct Mesh(BTreeMap<u32, Surface>);

#[derive(Default)]
struct Surface {
    positions: Vec<Vec3>,
    normals: Vec<Vec3>,
    indices: Vec<u32>,
}

impl Surface {
    fn face(&mut self, points: &[Vec3]) {
        let normal = (points[1] - points[0])
            .cross(points[2] - points[0])
            .normalize();
        assert!(normal.is_finite());
        let start = self.positions.len() as u32;
        self.positions.extend_from_slice(points);
        self.normals
            .extend(std::iter::repeat_n(normal, points.len()));
        for i in 2..points.len() as u32 {
            self.indices.extend([start, start + i - 1, start + i]);
        }
    }
}

impl Mesh {
    pub(super) fn block(&mut self, paint: u32, center: Point, size: Point) {
        let part = self.0.entry(paint).or_default();
        let half = Vec3::from(size) * 0.5;
        for axis in 0..3 {
            let u = Vec3::AXES[(axis + 1) % 3] * half;
            let v = Vec3::AXES[(axis + 2) % 3] * half;
            for sign in [-1., 1.] {
                let p = Vec3::from(center) + Vec3::AXES[axis] * half * sign;
                let a = u * sign;
                part.face(&[p - a - v, p + a - v, p + a + v, p - a + v]);
            }
        }
    }

    pub(super) fn drum(&mut self, paint: u32, center: Point, axis: Vec3, radius: f32, length: f32) {
        let part = self.0.entry(paint).or_default();
        let a = Vec3::from(center) - axis * length * 0.5;
        let b = a + axis * length;
        let u = axis.any_orthonormal_vector() * radius;
        let v = axis.cross(u);
        let rim = |i: f32| {
            let (sin, cos) = (std::f32::consts::TAU * i / 32.).sin_cos();
            u * cos + v * sin
        };
        for i in 0..32 {
            let l = rim(i as f32);
            let r = rim((i + 1) as f32);
            part.face(&[a, a + r, a + l]);
            part.face(&[b, b + l, b + r]);
            part.face(&[a + l, a + r, b + r, b + l]);
        }
    }

    // Sweep a closed section over a sequence of rings. A shared vertex at
    // each join keeps specular highlights continuous across cast housings.
    pub(super) fn loft(&mut self, paint: u32, rings: &[Vec<Vec3>]) {
        let part = self.0.entry(paint).or_default();
        let start = part.positions.len() as u32;
        let n = rings[0].len();
        for (j, ring) in rings.iter().enumerate() {
            assert_eq!(ring.len(), n);
            let lower = &rings[j.saturating_sub(1)];
            let upper = &rings[(j + 1).min(rings.len() - 1)];
            for i in 0..n {
                let next = (i + 1) % n;
                let along = ring[next] - ring[(i + n - 1) % n];
                let normal = along.cross(upper[i] - lower[i]).normalize();
                assert!(normal.is_finite());
                part.positions.push(ring[i]);
                part.normals.push(normal);
            }
        }
        for j in 1..rings.len() {
            let base = start + ((j - 1) * n) as u32;
            for i in 0..n {
                let a = base + i as u32;
                let b = base + ((i + 1) % n) as u32;
                part.indices
                    .extend([a, b, a + n as u32, b, b + n as u32, a + n as u32]);
            }
        }
    }

    pub(super) fn lathe(&mut self, paint: u32, origin: Vec3, axis: Vec3, profile: &[(f32, f32)]) {
        let u = axis.any_orthonormal_vector();
        let v = axis.cross(u);
        let rings: Vec<_> = profile
            .iter()
            .map(|&(height, radius)| {
                (0..64)
                    .map(|i| {
                        let (s, c) = (std::f32::consts::TAU * i as f32 / 64.).sin_cos();
                        origin + height * axis + radius * (u * c + v * s)
                    })
                    .collect()
            })
            .collect();
        self.loft(paint, &rings);
    }

    pub(super) fn save(self, path: &Path, unit: f32) -> io::Result<()> {
        mesh_file(path, unit, vec![("", Vec3::ZERO, self)])
    }
}

/// Parents are ordered from the fixed foot to the moving head. Each
/// pivot is given in the original model frame, before conversion to metres.
pub(super) fn mesh_file(path: &Path, unit: f32, parts: Vec<(&str, Vec3, Mesh)>) -> io::Result<()> {
    let mut doc = Document::default();
    let mut parent = Vec3::ZERO;
    let count = parts.len();
    for (i, (name, pivot, mesh)) in parts.into_iter().enumerate() {
        for (color, mut surface) in mesh.0 {
            for point in &mut surface.positions {
                *point = (*point - pivot) * unit;
            }
            doc.surface(color, surface);
        }
        let mut node = json!({"mesh":i});
        if !name.is_empty() {
            node["name"] = json!(name);
            node["translation"] = json!(((pivot - parent) * unit).to_array());
        }
        if i + 1 < count {
            node["children"] = json!([i + 1]);
        }
        doc.nodes.push(node);
        doc.meshes
            .push(json!({"primitives":std::mem::take(&mut doc.primitives)}));
        parent = pivot;
    }
    fs::create_dir_all(path.parent().unwrap())?;
    fs::File::create_new(path)?.write_all(&doc.finish())
}

#[derive(Default)]
struct Document {
    nodes: Vec<Value>,
    meshes: Vec<Value>,
    views: Vec<Value>,
    accessors: Vec<Value>,
    primitives: Vec<Value>,
    materials: Vec<Value>,
    bin: Vec<u8>,
}

impl Document {
    fn buffer(
        &mut self,
        values: impl Iterator<Item = [u8; 4]>,
        count: usize,
        kind: &str,
        component: u32,
    ) -> usize {
        let id = self.views.len();
        let start = self.bin.len();
        self.bin.extend(values.flatten());
        self.views
            .push(json!({"buffer":0,"byteOffset":start,"byteLength":self.bin.len()-start}));
        self.accessors
            .push(json!({"bufferView":id, "count":count,"componentType":component, "type":kind}));
        id
    }

    fn vectors(&mut self, data: &[Vec3]) -> usize {
        self.buffer(
            data.iter().flat_map(|v| v.to_array()).map(f32::to_le_bytes),
            data.len(),
            "VEC3",
            5126,
        )
    }

    fn surface(&mut self, color: u32, part: Surface) {
        let positions = self.vectors(&part.positions);
        let normals = self.vectors(&part.normals);
        let count = part.indices.len();
        let indices = self.buffer(
            part.indices.into_iter().map(u32::to_le_bytes),
            count,
            "SCALAR",
            5125,
        );
        let bounds = |op: fn(Vec3, Vec3) -> Vec3| {
            part.positions
                .iter()
                .copied()
                .reduce(op)
                .unwrap()
                .to_array()
        };
        self.accessors[positions]["min"] = json!(bounds(Vec3::min));
        self.accessors[positions]["max"] = json!(bounds(Vec3::max));
        self.primitives
            .push(json!({"material":self.materials.len(),"indices":indices,
            "attributes":{"POSITION":positions,"NORMAL":normals}}));
        let [finish, r, g, b] = color.to_be_bytes();
        let [r, g, b] = [r, g, b].map(|s| {
            let x = s as f32 / 255.;
            if x < 0.04045 {
                x / 12.92
            } else {
                ((x + 0.055) / 1.055).powf(2.4)
            }
        });
        self.materials
            .push(json!({"pbrMetallicRoughness":{"baseColorFactor":[r,g,b,1],
            "metallicFactor":0.17,"roughnessFactor":if finish==1 {0.10} else {0.58}}}));
    }

    fn finish(self) -> Vec<u8> {
        let mut metadata = json!({
            "asset":{"version":"2.0","generator":"Rumoca Lab catalog-assets"},
            "scene":0,"scenes":[{"nodes":[0]}],"nodes":self.nodes,
            "meshes":self.meshes,"materials":self.materials,
            "accessors":self.accessors,"bufferViews":self.views,"buffers":[{"byteLength":self.bin.len()}]
        });
        // An unrelated consumer can enable serde_json's preserve_order feature.
        metadata.sort_all_objects();
        let mut json = serde_json::to_vec(&metadata).unwrap();
        json.resize(json.len().next_multiple_of(4), b' ');
        let total = 28 + json.len() + self.bin.len();
        let mut bytes = b"glTF".to_vec();
        bytes.extend(2_u32.to_le_bytes());
        bytes.extend((total as u32).to_le_bytes());
        for (tag, chunk) in [(b"JSON", json), (b"BIN\0", self.bin)] {
            bytes.extend((chunk.len() as u32).to_le_bytes());
            bytes.extend(tag);
            bytes.extend(chunk);
        }
        bytes
    }
}
