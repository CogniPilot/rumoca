//! Reconstruct surveyed ground from compact millimetre elevations and cover
//! labels. Clip each material boundary inside the original height triangles.
pub(crate) mod lawn;
use crate::mesh::{encode, push, view};
use crate::rules::{ground_blend, ground_texture};
use anyhow::{Context, Result, ensure};
use glam::{Vec2, Vec3, vec3};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::collections::BTreeMap;

pub(crate) const CELLS: usize = 32;
pub(crate) const SUBDIVISIONS: usize = 4;
const POSTS: usize = CELLS + 1;
const SIDE: usize = CELLS * SUBDIVISIONS + 1;

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Patch {
    pub west: f32,
    /// Survey Z at the north edge, increasing towards the south.
    pub south: f32,
    pub step: f32,
    /// Row-major heights at the corners of the 32 x 32 elevation cells, in mm.
    pub heights: Vec<i32>,
    /// GroundCover.Context labels on a four-times finer grid.
    pub cover: Vec<u8>,
}

impl Patch {
    fn axis(&self, origin: f32) -> Result<[f32; SIDE]> {
        // Survey origins are multiples of the lattice step. Evaluate the same
        // world index on both sides of a boundary to avoid rounding twice.
        let base = (origin / self.step).round();
        let correction = origin - base * self.step;
        let positions = std::array::from_fn(|i| {
            (base + i as f32 / SUBDIVISIONS as f32) * self.step + correction
        });
        ensure!(
            positions.iter().all(|p| p.is_finite())
                && positions.array_windows().all(|[a, b]| a < b),
            "Invalid ground patch coordinates or spacing"
        );
        Ok(positions)
    }

    fn normals(&self, elevations: &[f32]) -> Vec<Vec3> {
        (0..elevations.len())
            .map(|i| {
                // The shared row or column is the only gradient data available
                // on both sides of an edge without downloading the neighbouring tile.
                let slope = |k: usize, stride: usize| {
                    if k == 0 || k == CELLS {
                        0.
                    } else {
                        elevations[i - stride] - elevations[i + stride]
                    }
                };
                vec3(slope(i % POSTS, 1), 2. * self.step, slope(i / POSTS, POSTS))
                    .normalize_or(Vec3::Y)
            })
            .collect()
    }

    fn weight(&self, i: usize, j: usize) -> Vec2 {
        let index = i + j * SIDE;
        if i == 0 || j == 0 || i == SIDE - 1 || j == SIDE - 1 {
            // Interpolate between shared posts even in the refined mesh. A
            // neighbouring coarse tile will cut the same material boundary.
            let edge = |k: usize| {
                let label = self.cover[k];
                let weights =
                    ground_blend::evaluate([(label == 0).into(), (label == 1).into(), 0.]);
                Vec2::from_array(weights.map(|w| w as f32))
            };
            let (along, stride) = if i == 0 || i == SIDE - 1 {
                (j, SIDE)
            } else {
                (i, 1)
            };
            let n = along % SUBDIVISIONS;
            if n == 0 {
                return edge(index);
            }
            let start = index - n * stride;
            return edge(start).lerp(
                edge(start + SUBDIVISIONS * stride),
                n as f32 / SUBDIVISIONS as f32,
            );
        }
        blend(&self.cover, index, SIDE, false)
    }

    pub fn generate(&self, near: bool) -> Result<Vec<u8>> {
        ensure!(
            self.heights.len() == POSTS * POSTS,
            "Invalid ground patch height count"
        );
        ensure!(
            self.cover.len() == SIDE * SIDE && self.cover.iter().all(|&v| v < 3),
            "Invalid ground patch cover"
        );
        ensure!(
            self.step.is_finite() && self.step > 0.,
            "Invalid ground patch step"
        );
        let x = self.axis(self.west)?;
        let z = self.axis(self.south)?;
        let h: Vec<_> = self.heights.iter().map(|&v| v as f32 * 0.001).collect();
        let n = self.normals(&h);
        let stride = if near { 1 } else { SUBDIVISIONS };
        let sample = |col: usize, row: usize| {
            let (i, j) = (col * stride, row * stride);
            let (a, b) = (
                (i / SUBDIVISIONS).min(CELLS - 1),
                (j / SUBDIVISIONS).min(CELLS - 1),
            );
            let u = i as f32 / SUBDIVISIONS as f32 - a as f32;
            let v = j as f32 / SUBDIVISIONS as f32 - b as f32;
            // NW to SE diagonal, as in the regional contact mesh.
            let nw = a + b * POSTS;
            let se = nw + POSTS + 1;
            let other = nw + if u >= v { 1 } else { POSTS };
            let [p, q, r] = [1. - u.max(v), u.min(v), (u - v).abs()];
            let y = h[nw] * p + h[se] * q + h[other] * r;
            let normal = (n[nw] * p + n[se] * q + n[other] * r).normalize_or(Vec3::Y);
            Point {
                pos: vec3(x[i], y, z[j]),
                normal,
                weight: self.weight(i, j),
            }
        };
        let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
        let mut bin = Vec::new();
        tessellate((SIDE - 1) / stride, sample, &mut doc, &mut bin)?;
        encode(&mut doc, &bin)
    }
}

pub(crate) fn blend(labels: &[u8], i: usize, side: usize, parking: bool) -> Vec2 {
    let (x, y) = (i % side, i / side);
    let mut weights = [0.; 3];
    let sample = |x: usize| {
        [
            (x.saturating_sub(1), 1.),
            (x, 2.),
            ((x + 1).min(side - 1), 1.),
        ]
    };
    for (j, v) in sample(y) {
        for (k, u) in sample(x) {
            weights[labels[j * side + k] as usize] += u * v / 16.;
        }
    }
    let value = ground_blend::evaluate([weights[0], weights[1], parking.into()]);
    Vec2::from_array(value.map(|w| w as f32))
}

pub(crate) const MATERIALS: [(&str, &str, [f32; 4]); 3] = [
    ("Lawn", "lawn", [1., 1., 1., 1.]),
    ("Pale paving", "slab", [0.55, 0.52, 0.47, 1.]),
    ("Dark paving", "asphalt", [0.20, 0.20, 0.215, 1.]),
];

pub(crate) fn files(stem: &str) -> [String; 3] {
    let ext = if stem == "lawn" { "jpg" } else { "png" };
    [
        format!("{stem}.{ext}"),
        format!("{stem}-normal.png"),
        format!("{stem}-roughness.png"),
    ]
}

const STRIDE: usize = 36;

#[derive(Clone, Copy)]
pub(crate) struct Point {
    pub(crate) pos: Vec3,
    pub(crate) normal: Vec3,
    pub(crate) weight: Vec2,
}
impl Point {
    fn mix(self, b: Self, t: f32) -> Self {
        Self {
            pos: self.pos.lerp(b.pos, t),
            normal: self.normal.lerp(b.normal, t).normalize(),
            weight: self.weight.lerp(b.weight, t),
        }
    }
    fn encode(self, bytes: &mut Vec<u8>, alpha: f32) {
        let [u, v, r, g, b] =
            ground_texture::evaluate([self.pos.x.into(), self.pos.z.into()]).map(|n| n as f32);
        bytes.extend(
            self.pos
                .to_array()
                .into_iter()
                .chain(self.normal.to_array())
                .chain([u, v])
                .flat_map(f32::to_le_bytes),
        );
        bytes.extend([r, g, b, alpha].map(|k| (k * 255.).round() as u8));
    }
}

#[derive(Default)]
struct Mesh {
    lawn_overlay: bool,
    points: Vec<Point>,
    cuts: BTreeMap<(usize, u32, u32), u32>,
    indices: [Vec<u32>; 3],
}

impl Mesh {
    fn cut(&mut self, a: u32, b: u32, axis: usize) -> u32 {
        let (a, b) = (a.min(b), a.max(b));
        let p = self.points[a as usize];
        let q = self.points[b as usize];
        let (u, v) = (p.weight[axis], q.weight[axis]);
        if u == 0. {
            return a;
        }
        if v == 0. {
            return b;
        }
        *self.cuts.entry((axis, a, b)).or_insert_with(|| {
            let i = self.points.len() as u32;
            self.points.push(p.mix(q, u / (u - v)));
            i
        })
    }

    fn partition(&mut self, face: &[u32], axis: usize) {
        let mut prev = *face.last().unwrap();
        let mut k = usize::from(self.points[prev as usize].weight[axis] < 0.);
        // Allocate cut polygons only on actual material boundaries.
        if face
            .iter()
            .all(|&i| usize::from(self.points[i as usize].weight[axis] < 0.) == k)
        {
            if axis == 0 && k == 1 {
                self.partition(face, 1);
            } else {
                self.fan(face, if k == 0 { axis } else { 2 });
            }
            return;
        }
        let mut side = [Vec::with_capacity(5), Vec::with_capacity(5)];
        for &i in face {
            let next = usize::from(self.points[i as usize].weight[axis] < 0.);
            if k != next {
                let j = self.cut(prev, i, axis);
                side[k].push(j);
                side[next].push(j);
            }
            side[next].push(i);
            prev = i;
            k = next;
        }
        self.fan(&side[0], axis);
        if axis == 0 && side[1].len() >= 3 {
            self.partition(&side[1], 1);
        } else {
            self.fan(&side[1], 2);
        }
    }

    fn fan(&mut self, face: &[u32], material: usize) {
        for j in 2..face.len() {
            let [a, b, c] = [face[0], face[j - 1], face[j]];
            if a != b && b != c && a != c {
                self.indices[material].extend([a, b, c]);
            }
        }
    }

    fn attributes(&self, doc: &mut Value, bin: &mut Vec<u8>) -> Value {
        let mut min = Vec3::splat(f32::INFINITY);
        let mut max = -min;
        let mut bytes = Vec::with_capacity(self.points.len() * STRIDE);
        for &point in &self.points {
            point.encode(
                &mut bytes,
                if self.lawn_overlay {
                    point.weight.x
                } else {
                    1.
                },
            );
            min = min.min(point.pos);
            max = max.max(point.pos);
        }
        let vertex = view(
            doc,
            bin,
            &bytes,
            json!({"target":34962,"byteStride":STRIDE}),
        );
        let mut attrs = json!({});
        for (name, offset, kind) in [
            ("POSITION", 0, "VEC3"),
            ("NORMAL", 12, "VEC3"),
            ("TEXCOORD_0", 24, "VEC2"),
            ("COLOR_0", 32, "VEC4"),
        ] {
            let mut a = json!({"bufferView":vertex,"byteOffset":offset,"componentType":5126,"count":self.points.len(),"type":kind});
            if name == "POSITION" {
                a["min"] = json!(min.to_array());
                a["max"] = json!(max.to_array());
            } else if name == "COLOR_0" {
                a["componentType"] = json!(5121);
                a["normalized"] = json!(true);
            }
            attrs[name] = json!(push(doc, "accessors", a));
        }
        attrs
    }

    fn write(&self, doc: &mut Value, bin: &mut Vec<u8>) -> Result<()> {
        let attrs = self.attributes(doc, bin);
        let mut primitives = Vec::new();
        let shadows = json!({"receivesShadow":true,"castsShadow":false});
        for (triangles, (name, stem, tint)) in self.indices.iter().zip(MATERIALS) {
            if triangles.is_empty() {
                continue;
            }
            let [albedo, normal, rough] = files(stem).map(|uri| {
                let image = push(doc, "images", json!({"uri":uri}));
                push(doc, "textures", json!({"source":image}))
            });
            let material = push(
                doc,
                "materials",
                json!({
                    "name":name,"normalTexture":{"index":normal,"scale":0.82},"extras":shadows,
                    "pbrMetallicRoughness":{"baseColorTexture":{"index":albedo},"baseColorFactor":tint,
                        "metallicFactor":0.,"metallicRoughnessTexture":{"index":rough}}
                }),
            );
            let compact = self.points.len() <= u16::MAX as usize;
            if self.lawn_overlay {
                doc["materials"][material]["alphaMode"] = json!("BLEND");
            }
            let data: Vec<u8> = if compact {
                triangles
                    .iter()
                    .flat_map(|&n| (n as u16).to_le_bytes())
                    .collect()
            } else {
                triangles.iter().flat_map(|n| n.to_le_bytes()).collect()
            };
            let faces = view(doc, bin, &data, json!({"target":34963}));
            let indices = push(
                doc,
                "accessors",
                json!({"bufferView":faces,"componentType":if compact{5123}else{5125},"type":"SCALAR","count":triangles.len()}),
            );
            primitives.push(
                json!({"attributes":attrs,"indices":indices,"material":material,"extras":shadows}),
            );
        }
        let mesh = push(
            doc,
            "meshes",
            json!({"name":"Ground","primitives":primitives,"extras":shadows}),
        );
        let node = push(
            doc,
            "nodes",
            json!({"name":"Ground","mesh":mesh,"extras":shadows}),
        );
        doc["scenes"][0]
            .as_object_mut()
            .context("Missing scene")?
            .entry("nodes")
            .or_insert_with(|| json!([]))
            .as_array_mut()
            .context("Invalid nodes")?
            .push(json!(node));
        Ok(())
    }
}

pub(crate) fn tessellate(
    cells: usize,
    sample: impl Fn(usize, usize) -> Point,
    doc: &mut Value,
    bin: &mut Vec<u8>,
) -> Result<()> {
    let mut mesh = Mesh::default();
    for j in 0..=cells {
        for i in 0..=cells {
            mesh.points.push(sample(i, j));
        }
    }
    let side = (cells + 1) as u32;
    for j in 0..cells {
        for i in 0..cells {
            let a = j as u32 * side + i as u32;
            let d = a + side;
            mesh.partition(&[a, d + 1, a + 1], 0);
            mesh.partition(&[a, d, d + 1], 0);
        }
    }
    mesh.write(doc, bin)
}

#[cfg(test)]
mod tests {
    use super::*;
    use glam::vec2;

    fn sample() -> Patch {
        Patch {
            west: -12.,
            south: 9.5,
            step: 4.,
            heights: vec![1000; POSTS * POSTS],
            cover: vec![0; SIDE * SIDE],
        }
    }

    fn read(bytes: &[u8]) -> (Value, &[u8]) {
        assert_eq!(&bytes[..4], b"glTF");
        let end = 20 + u32::from_le_bytes(bytes[12..16].try_into().unwrap()) as usize;
        let doc: Value = serde_json::from_slice(&bytes[20..end]).unwrap();
        let view = &doc["bufferViews"][0];
        assert_eq!(view["byteStride"], STRIDE);
        let start = end + 8 + view["byteOffset"].as_u64().unwrap() as usize;
        let len = view["byteLength"].as_u64().unwrap() as usize;
        (doc, &bytes[start..start + len])
    }

    #[test]
    fn refinement_preserves_posts_and_follows_the_contact_diagonal() -> Result<()> {
        let mut p = sample();
        p.heights[1] = 9000;
        p.heights[POSTS] = 5000;
        p.heights[POSTS + 1] = 3000;
        let near = p.generate(true)?;
        let far = p.generate(false)?;
        let vertices = |bytes: &[u8]| read(bytes).1.as_chunks::<STRIDE>().0.to_vec();
        let (fine, coarse) = (vertices(&near), vertices(&far));
        assert_eq!(fine.len(), SIDE * SIDE);
        assert_eq!(coarse.len(), POSTS * POSTS);
        for (k, vertex) in coarse.iter().enumerate() {
            assert_eq!(vertex, &fine[(k / POSTS * SIDE + k % POSTS) * SUBDIVISIONS]);
        }
        let h =
            |i: usize, j: usize| f32::from_le_bytes(fine[j * SIDE + i][4..8].try_into().unwrap());
        for (i, j, value) in [(3, 1, 5.5), (1, 3, 3.5), (2, 2, 2.)] {
            assert!((h(i, j) - value).abs() < 1e-5);
        }
        Ok(())
    }

    #[test]
    fn adjacent_patches_agree_without_having_each_others_interior() -> Result<()> {
        let mut west = sample();
        let mut east = sample();
        west.step = 14.3179;
        east.step = west.step;
        west.west = -11. * CELLS as f32 * west.step;
        east.west = -10. * CELLS as f32 * east.step;
        east.cover.fill(2);
        east.heights.fill(6000);
        for i in 0..POSTS {
            west.heights[i * POSTS + CELLS] = 1000 + 100 * i as i32;
            east.heights[i * POSTS] = 1000 + 100 * i as i32;
        }
        for i in 0..SIDE {
            east.cover[i * SIDE] = 0;
        }
        west.cover[SUBDIVISIONS * SIDE + SIDE - 1] = 2;
        east.cover[SUBDIVISIONS * SIDE] = 2;
        let expected = east.weight(0, 0).lerp(east.weight(0, SUBDIVISIONS), 0.5);
        assert_eq!(west.weight(SIDE - 1, SUBDIVISIONS / 2), expected);
        let (a, b) = (west.generate(true)?, east.generate(false)?);
        let (a, b) = (read(&a).1, read(&b).1);
        for j in 0..POSTS {
            let left = (j * SUBDIVISIONS * SIDE + SIDE - 1) * STRIDE;
            let right = j * POSTS * STRIDE;
            assert_eq!(&a[left..left + STRIDE], &b[right..right + STRIDE]);
        }
        Ok(())
    }

    #[test]
    fn replay_uses_shared_ground_maps_and_stable_material_order() -> Result<()> {
        let mut p = sample();
        for row in p.cover.chunks_exact_mut(SIDE) {
            row[40..80].fill(1);
            row[80..].fill(2);
        }
        let bytes = serde_json::to_vec(&p)?;
        let replay: Patch = serde_json::from_slice(&bytes)?;
        let glb = p.generate(false)?;
        assert_eq!(replay.generate(false)?, glb);
        let (doc, _) = read(&glb);
        assert_eq!(doc["materials"].as_array().unwrap().len(), 3);
        for (i, (name, stem, _)) in MATERIALS.into_iter().enumerate() {
            let material = &doc["materials"][i];
            assert_eq!(material["name"], name);
            for (j, file) in files(stem).into_iter().enumerate() {
                assert_eq!(doc["images"][3 * i + j]["uri"], file);
            }
            assert_eq!(
                material["extras"],
                json!({"castsShadow":false,"receivesShadow":true})
            );
        }
        Ok(())
    }

    #[test]
    fn malformed_ground_is_rejected_before_sampling_either_level() {
        for near in [false, true] {
            let mut p = sample();
            p.cover[1] = 3;
            assert!(p.generate(near).is_err());
            p.cover[1] = 0;
            p.heights.pop();
            assert!(p.generate(near).is_err());
            p.heights.push(0);
            p.cover.pop();
            assert!(p.generate(near).is_err());
            p.cover.push(0);
            for step in [0., -1., f32::NAN, f32::INFINITY, f32::MAX] {
                p.step = step;
                assert!(p.generate(near).is_err());
            }
            p.step = 4.;
            p.west = f32::NAN;
            assert!(p.generate(near).is_err());
        }
    }

    #[test]
    fn three_finishes_partition_one_sloping_face_without_gaps() {
        let mut mesh = Mesh::default();
        for (pos, weight) in [
            (Vec3::ZERO, Vec2::ONE),
            (vec3(0., 2., 1.), vec2(-1., 1.)),
            (vec3(1., 3., 0.), -Vec2::ONE),
        ] {
            mesh.points.push(Point {
                pos,
                normal: Vec3::Y,
                weight,
            });
        }
        mesh.partition(&[0, 1, 2], 0);
        let mut total = 0.;
        for faces in &mesh.indices {
            assert!(!faces.is_empty());
            for triangle in faces.as_chunks::<3>().0 {
                let [a, b, c] = triangle.map(|k| mesh.points[k as usize].pos);
                let area = (b - a).cross(c - a).y;
                assert!(area > 0.);
                total += area;
            }
        }
        assert!((total - 1.).abs() < 1e-6);
        assert!(
            mesh.points
                .iter()
                .all(|p| (p.pos.y - 3. * p.pos.x - 2. * p.pos.z).abs() < 1e-5)
        );
        let mut doc = json!({"scenes":[{}]});
        mesh.write(&mut doc, &mut Vec::new()).unwrap();
        let expected = json!({"receivesShadow":true,"castsShadow":false});
        assert_eq!(doc["meshes"][0]["extras"], expected);
        assert_eq!(doc["nodes"][0]["extras"], expected);
        for primitive in doc["meshes"][0]["primitives"].as_array().unwrap() {
            assert_eq!(primitive["extras"], expected);
            let index = primitive["material"].as_u64().unwrap() as usize;
            assert_eq!(doc["materials"][index]["extras"], expected);
        }
    }
}
