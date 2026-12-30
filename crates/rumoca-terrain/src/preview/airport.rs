//! Place the original Purdue pack in the survey frame. The existing runway,
//! terminal and tower meshes retain their original materials and local axes.
use super::{
    glb,
    surface::{EXTENT, Grid},
};
use crate::{
    rules::{ground_layer, survey_join},
    sites::{self, TAPAWINGO},
};
use anyhow::{Context, Result, ensure};
use glam::{Vec2, Vec3};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
    sync::OnceLock,
};

const DATUM: f32 = 184.7088;
pub(super) const NAME: &str = "PurdueAirport.glb";

pub(super) fn origin() -> [f32; 2] {
    static ORIGIN: OnceLock<[f32; 2]> = OnceLock::new();
    *ORIGIN.get_or_init(|| {
        let [x, y] = sites::lafayette([0., 0.]);
        let [w, s, e, n] = TAPAWINGO.bounds;
        [x - (w + e) / 2., y - (s + n) / 2.].map(|d| (d * TAPAWINGO.scale()) as f32)
    })
}
pub(super) fn airport_point(east: f32, north: f32) -> [f32; 2] {
    let [e, n] = origin();
    [east - e, north - n]
}

pub(super) fn join_radius() -> f32 {
    survey_join::evaluate([0.; 3])[1] as f32
}

fn attribute<'a>(
    doc: &Value,
    bin: &'a [u8],
    id: &Value,
    ty: &str,
    component: u64,
) -> Result<&'a [u8]> {
    let accessor = &doc["accessors"][id.as_u64().context("Missing airport attribute")? as usize];
    let view = &doc["bufferViews"][accessor["bufferView"]
        .as_u64()
        .context("Missing airport view")? as usize];
    ensure!(
        accessor["type"] == ty
            && accessor["componentType"] == component
            && view["byteStride"].is_null()
            && accessor["byteOffset"].as_u64().unwrap_or(0) == 0,
        "Unexpected PurdueAirport attribute format"
    );
    let offset = view["byteOffset"].as_u64().unwrap_or(0) as usize;
    let len = view["byteLength"]
        .as_u64()
        .context("Missing airport view length")? as usize;
    bin.get(offset..offset + len)
        .context("Truncated airport view")
}
fn floats<const N: usize>(doc: &Value, bin: &[u8], id: &Value) -> Result<Vec<[f32; N]>> {
    let bytes = attribute(doc, bin, id, &format!("VEC{N}"), 5126)?;
    Ok(bytes
        .chunks_exact(4 * N)
        .map(|b| std::array::from_fn(|i| f32::from_le_bytes(b[4 * i..][..4].try_into().unwrap())))
        .collect())
}

// Read the graded lattice itself, including the irregular 100/400 m transitions.
// These are the vertices evaluated by PurdueAirport.Terrain.elevation.
struct Terrain {
    east: Vec<f32>,
    north: Vec<f32>,
    heights: Vec<f32>,
}
impl Terrain {
    fn read(doc: &Value, bin: &[u8]) -> Result<Self> {
        let mut x = BTreeSet::new();
        let mut y = BTreeSet::new();
        let mut data = BTreeMap::new();
        for i in 0..3 {
            let id = &doc["meshes"][i]["primitives"][0]["attributes"]["POSITION"];
            for [e, h, z] in floats::<3>(doc, bin, id)? {
                let key = (e as i32, -z as i32);
                ensure!(
                    e == key.0 as f32 && -z == key.1 as f32,
                    "Unexpected fractional airport station"
                );
                x.insert(key.0);
                y.insert(key.1);
                data.insert(key, h + DATUM);
            }
        }
        ensure!(
            x.len() * y.len() == data.len() && x.len() > 1 && y.len() > 1,
            "Incomplete airport ground lattice"
        );
        let heights = y
            .iter()
            .flat_map(|n| x.iter().map(|e| data[&(*e, *n)]))
            .collect();
        Ok(Self {
            east: x.into_iter().map(|v| v as f32).collect(),
            north: y.into_iter().map(|v| v as f32).collect(),
            heights,
        })
    }
    // Use the original lattice before clipping or blending changes the stations.
    // A material shared with a raised structure must still cast its shadow.
    fn shadow_roles(&self, doc: &mut Value, bin: &[u8]) -> Result<()> {
        let mut separation = BTreeMap::<usize, f32>::new();
        for mesh in doc["meshes"].as_array().context("Missing airport meshes")? {
            for part in mesh["primitives"]
                .as_array()
                .context("Missing primitives")?
            {
                let id = part["material"].as_u64().context("Missing material")? as usize;
                let positions = floats::<3>(doc, bin, &part["attributes"]["POSITION"])?;
                let peak = separation.entry(id).or_default();
                for [east, height, south] in positions {
                    let gap = (height + DATUM - self.sample(east, -south)).abs();
                    *peak = peak.max(gap);
                }
            }
        }
        for (id, peak) in separation {
            let mat = doc["materials"].get_mut(id).context("Invalid material")?;
            mat["extras"]["castsShadow"] = json!(ground_layer::evaluate([peak.into()])[0] > 0.);
        }
        Ok(())
    }

    fn sample(&self, east: f32, north: f32) -> f32 {
        let axis = |samples: &[f32], v: f32| {
            let j = samples
                .partition_point(|s| *s < v)
                .clamp(1, samples.len() - 1);
            (
                j - 1,
                ((v - samples[j - 1]) / (samples[j] - samples[j - 1])).clamp(0., 1.),
            )
        };
        let (i, u) = axis(&self.east, east);
        let (j, v) = axis(&self.north, north);
        let row = self.east.len();
        let k = i + j * row;
        let [a, b, c, d] = [k, k + 1, k + row, k + row + 1].map(|p| self.heights[p]);
        if u + v <= 1. {
            a + u * (b - a) + v * (c - a)
        } else {
            d + (1. - u) * (c - d) + (1. - v) * (b - d)
        }
    }
}

pub(super) struct Frame<'a> {
    grid: &'a Grid,
    terrain: Terrain,
    doc: Value,
    bin: Vec<u8>,
    radius: f32,
}
impl<'a> Frame<'a> {
    pub(super) fn new(grid: &'a Grid) -> Result<Self> {
        let path = sites::source(&TAPAWINGO)
            .join("../Visualization")
            .join(NAME);
        let (doc, bin) =
            glb::decode(&fs::read(&path).with_context(|| path.display().to_string())?)?;
        let terrain = Terrain::read(&doc, &bin)?;
        Ok(Self {
            grid,
            terrain,
            doc,
            bin,
            radius: join_radius(),
        })
    }

    pub(super) fn elevation(&self, east: f32, north: f32) -> f32 {
        let gap = east.abs().max(north.abs()) - self.grid.size / 2.;
        if gap <= 0. {
            return self.grid.at(east, -north);
        }
        let [x, y] = airport_point(east, north);
        let height = self.terrain.sample(x, y);
        if gap >= self.radius {
            return height;
        }
        survey_join::evaluate([gap.into(), self.grid.at(east, -north).into(), height.into()])[0]
            as f32
    }

    pub(super) fn export(&self, path: &Path) -> Result<()> {
        let [east, north] = origin();
        let translation = Vec3::new(east, DATUM, -north);
        let mut doc = self.doc.clone();
        self.terrain.shadow_roles(&mut doc, &self.bin)?;
        let mut bin = self.bin.clone();
        for node in doc["nodes"]
            .as_array_mut()
            .context("Missing airport nodes")?
        {
            node["translation"] = json!(translation.to_array());
        }
        let n = doc["meshes"]
            .as_array()
            .context("Missing airport meshes")?
            .len();
        for i in (0..=4).chain(18..n) {
            let mut mesh = Patch::read(&self.doc, &self.bin, i, translation)?;
            let indices = mesh.clip(self, i);
            if indices != mesh.indices {
                mesh.replace(&mut doc, &mut bin, i, &indices, translation);
            }
        }
        fs::write(path, glb::encode(&mut doc, &bin)?)?;
        Ok(())
    }
}

#[derive(Clone, Copy)]
struct Vertex {
    p: Vec3,
    normal: Vec3,
    uv: Vec2,
}
impl Vertex {
    fn cut(self, b: Self, axis: usize, bound: f32) -> Self {
        let t = (bound - self.p[axis]) / (b.p[axis] - self.p[axis]);
        let mut p = self.p.lerp(b.p, t);
        p[axis] = bound;
        Self {
            p,
            normal: self.normal.lerp(b.normal, t),
            uv: self.uv.lerp(b.uv, t),
        }
    }
    fn adapt(&mut self, frame: &Frame, water: bool) {
        let e = self.p.x;
        let n = -self.p.z;
        if e.abs().max(n.abs()) > frame.grid.size / 2. + frame.radius {
            return;
        }
        let h = frame.elevation(e, n);
        if water {
            let [x, y] = airport_point(e, n);
            self.p.y += h - frame.terrain.sample(x, y);
        } else {
            self.p.y = h;
            self.normal = Vec3::new(
                h - frame.elevation(e + 0.5, n),
                0.5,
                h - frame.elevation(e, n - 0.5),
            )
            .normalize();
        }
    }
}

// Slice the original textured triangles only in the transition band. Split
// along every boundary sample, so adjacent survey tiles meet even at LOD 0.
fn pieces(mut face: Vec<Vertex>, axis: usize, cuts: &[f32]) -> Vec<Vec<Vertex>> {
    let lo = face.iter().map(|v| v.p[axis]).fold(f32::INFINITY, f32::min);
    let hi = face
        .iter()
        .map(|v| v.p[axis])
        .fold(f32::NEG_INFINITY, f32::max);
    let mut result = Vec::new();
    for &plane in cuts
        .iter()
        .skip_while(|x| **x <= lo)
        .take_while(|x| **x < hi)
    {
        let mut left = Vec::new();
        let mut right = Vec::new();
        let mut a = *face.last().unwrap();
        for &b in &face {
            if (a.p[axis] - plane) * (b.p[axis] - plane) < 0. {
                let p = a.cut(b, axis, plane);
                left.push(p);
                right.push(p);
            }
            if b.p[axis] <= plane {
                left.push(b);
            }
            if b.p[axis] >= plane {
                right.push(b);
            }
            a = b;
        }
        result.push(left);
        face = right;
    }
    result.push(face);
    result
}

fn outside(face: &[Vertex], edge: f32) -> bool {
    [0, 2]
        .iter()
        .any(|&i| face.iter().all(|v| v.p[i] >= edge) || face.iter().all(|v| v.p[i] <= -edge))
}
fn inside(face: &[Vertex], edge: f32) -> bool {
    face.iter().all(|v| v.p.x.abs().max(v.p.z.abs()) <= edge)
}

fn append_face(
    frame: &Frame,
    mut face: Vec<Vertex>,
    vertices: &mut Vec<Vertex>,
    indices: &mut Vec<u32>,
    water: bool,
) {
    if inside(&face, frame.grid.size / 2.) || face.len() < 3 {
        return;
    }
    let base = vertices.len() as u32;
    for v in &mut face {
        v.adapt(frame, water);
    }
    for j in 2..face.len() as u32 {
        indices.extend([base, base + j - 1, base + j]);
    }
    vertices.extend(face);
}

struct Patch {
    vertices: Vec<Vertex>,
    indices: Vec<u32>,
    textured: bool,
}
impl Patch {
    fn read(doc: &Value, bin: &[u8], i: usize, offset: Vec3) -> Result<Self> {
        let p = &doc["meshes"][i]["primitives"][0];
        let a = &p["attributes"];
        let pos = floats::<3>(doc, bin, &a["POSITION"])?;
        let normals = floats::<3>(doc, bin, &a["NORMAL"])?;
        let textured = !a["TEXCOORD_0"].is_null();
        let uv = if textured {
            floats::<2>(doc, bin, &a["TEXCOORD_0"])?
        } else {
            vec![[0.; 2]; pos.len()]
        };
        ensure!(
            pos.len() == normals.len() && pos.len() == uv.len(),
            "Invalid airport attribute counts"
        );
        let vertices = pos
            .iter()
            .enumerate()
            .map(|(j, &p)| Vertex {
                p: Vec3::from_array(p) + offset,
                normal: normals[j].into(),
                uv: uv[j].into(),
            })
            .collect();
        let indices = attribute(doc, bin, &p["indices"], "SCALAR", 5123)?
            .as_chunks::<2>()
            .0
            .iter()
            .map(|b| u16::from_le_bytes(*b) as u32)
            .collect();
        Ok(Self {
            vertices,
            indices,
            textured,
        })
    }

    fn clip(&mut self, frame: &Frame, i: usize) -> Vec<u32> {
        let mut indices = Vec::new();
        let edge = frame.grid.size / 2.;
        let outer = edge + frame.radius;
        let bands = (0..=8).map(|k| edge + k as f32 * frame.radius / 8.);
        let cuts: Vec<_> = bands
            .clone()
            .rev()
            .map(|v| -v)
            .chain((1..EXTENT).map(|k| (k as f32 / EXTENT as f32 - 0.5) * frame.grid.size))
            .chain(bands)
            .collect();
        let radial: Vec<_> = cuts.iter().copied().filter(|v| v.abs() >= edge).collect();
        let rows = |col: Vec<Vertex>| {
            let y = if col.iter().any(|v| v.p.x.abs() > edge) {
                &cuts
            } else {
                &radial
            };
            pieces(col, 2, y)
        };
        for t in self.indices.as_chunks::<3>().0 {
            let tri = t.map(|k| self.vertices[k as usize]);
            if outside(&tri, outer) {
                indices.extend(t);
                continue;
            }
            if inside(&tri, edge) || i >= 18 {
                continue;
            }
            let x = if tri.iter().any(|v| v.p.z.abs() > edge) {
                &cuts
            } else {
                &radial
            };
            for face in pieces(tri.to_vec(), 0, x).into_iter().flat_map(rows) {
                append_face(frame, face, &mut self.vertices, &mut indices, i == 4);
            }
        }
        indices
    }

    fn replace(&self, doc: &mut Value, bin: &mut Vec<u8>, i: usize, indices: &[u32], offset: Vec3) {
        let p = doc["meshes"][i]["primitives"][0].clone();
        let mut attribute = |id: &Value, data: Vec<u8>, count: usize, index: bool| {
            let a = &mut doc["accessors"][id.as_u64().unwrap() as usize];
            a["count"] = json!(count);
            if index {
                a["componentType"] = json!(5125);
            }
            let view = a["bufferView"].as_u64().unwrap() as usize;
            let v = &mut doc["bufferViews"][view];
            v["byteOffset"] = json!(bin.len());
            v["byteLength"] = json!(data.len());
            bin.extend_from_slice(&data);
        };
        let data = indices.iter().flat_map(|v| v.to_le_bytes()).collect();
        attribute(&p["indices"], data, indices.len(), true);
        if i >= 18 {
            return;
        }
        let a = &p["attributes"];
        let mut low = Vec3::splat(f32::INFINITY);
        let mut high = Vec3::splat(f32::NEG_INFINITY);
        let (mut pos, mut normal, mut uv) = (Vec::new(), Vec::new(), Vec::new());
        for v in &self.vertices {
            let point = v.p - offset;
            low = low.min(point);
            high = high.max(point);
            pos.extend(point.to_array().into_iter().flat_map(f32::to_le_bytes));
            normal.extend(v.normal.to_array().into_iter().flat_map(f32::to_le_bytes));
            if self.textured {
                uv.extend(v.uv.to_array().into_iter().flat_map(f32::to_le_bytes));
            }
        }
        let count = self.vertices.len();
        attribute(&a["POSITION"], pos, count, false);
        attribute(&a["NORMAL"], normal, count, false);
        if self.textured {
            attribute(&a["TEXCOORD_0"], uv, count, false);
        }
        let accessor = &mut doc["accessors"][a["POSITION"].as_u64().unwrap() as usize];
        accessor["min"] = json!(low.to_array());
        accessor["max"] = json!(high.to_array());
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn original_runway_and_survey_perimeter_use_the_same_frame() -> Result<()> {
        let grid = Grid {
            size: 1827.1776,
            z: vec![160.; (EXTENT + 1).pow(2)],
        };
        let frame = Frame::new(&grid)?;
        let dir = tempfile::tempdir()?;
        let path = dir.path().join(NAME);
        frame.export(&path)?;
        let (doc, _) = glb::decode(&fs::read(path)?)?;
        for (i, material) in doc["materials"].as_array().unwrap().iter().enumerate() {
            assert_eq!(
                material["extras"]["castsShadow"],
                i >= 10,
                "{}",
                material["name"]
            );
            assert_eq!(material["extras"]["receivesShadow"], true);
        }
        let [e, n] = origin();
        assert!((frame.elevation(e - 957.30255, n + 116.91811) - 182.9).abs() < 0.02);
        assert_eq!(airport_point(e, n), [0., 0.]);
        let edge = -grid.size / 2.;
        assert_eq!(frame.elevation(edge, 0.), 160.);
        assert!((frame.elevation(edge - 0.1, 0.) - 160.).abs() < 0.001);
        Ok(())
    }
}
