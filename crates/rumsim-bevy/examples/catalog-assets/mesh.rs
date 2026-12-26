use bevy::math::Vec3;
use serde_json::{Value, json};
use std::{collections::BTreeMap, io, path::Path};

pub type Point = [f32; 3];
#[derive(Default)]
pub struct Mesh(BTreeMap<u32, Surface>);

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
    pub fn block(&mut self, paint: u32, center: Point, size: Point) {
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

    pub fn drum(&mut self, paint: u32, center: Point, axis: Vec3, radius: f32, length: f32) {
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

    pub fn save(self, path: &Path, unit: f32) -> io::Result<()> {
        let mut glb = Document::default();
        for (color, mut surface) in self.0 {
            for p in &mut surface.positions {
                *p *= unit;
            }
            glb.surface(color, surface);
        }
        std::fs::create_dir_all(path.parent().unwrap())?;
        std::fs::write(path, glb.finish())
    }
}

#[derive(Default)]
struct Document {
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
        let [_, r, g, b] = color.to_be_bytes();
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
            "metallicFactor":0.17,"roughnessFactor":0.58}}));
    }

    fn finish(self) -> Vec<u8> {
        let mut json=serde_json::to_vec(&json!({
            "asset":{"version":"2.0","generator":"Rumoca Sim catalog-assets"},
            "scene":0,"scenes":[{"nodes":[0]}],"nodes":[{"mesh":0}],
            "meshes":[{"primitives":self.primitives}],"materials":self.materials,
            "accessors":self.accessors,"bufferViews":self.views,"buffers":[{"byteLength":self.bin.len()}]
        })).unwrap();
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
