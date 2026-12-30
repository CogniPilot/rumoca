//! Read just the static ground triangles and installed spotlights from the pack GLB.
use super::Survey;
use anyhow::{Context, Result, ensure};
use serde_json::Value;

type Point = [f64; 3];

#[derive(Default)]
pub(super) struct Terrain(Vec<[Point; 3]>);

impl Terrain {
    /// Highest intersection of a vertical ray with the survey or its paving.
    pub(super) fn height(&self, x: f64, z: f64) -> Option<f64> {
        self.0
            .iter()
            .filter_map(|&[a, b, c]| {
                let [ax, ay, az] = a;
                let (bx, bz) = (b[0] - ax, b[2] - az);
                let (cx, cz) = (c[0] - ax, c[2] - az);
                let det = bx * cz - cx * bz;
                let u = ((x - ax) * cz - (z - az) * cx) / det;
                let v = ((z - az) * bx - (x - ax) * bz) / det;
                (u >= 0. && v >= 0. && u + v <= 1.).then(|| ay + u * (b[1] - ay) + v * (c[1] - ay))
            })
            .reduce(f64::max)
    }

    fn mesh(&mut self, scene: &Scene<'_>, mesh: &Value, node: usize) -> Result<()> {
        for p in mesh["primitives"]
            .as_array()
            .context("Missing terrain geometry")?
        {
            ensure!(
                p["mode"].is_null() || p["mode"] == 4,
                "Expected terrain triangles"
            );
            let (_, positions) = scene.accessor(&p["attributes"]["POSITION"], "VEC3")?;
            let points = positions
                .as_chunks::<12>()
                .0
                .iter()
                .map(|chunk| scene.world_point(node, position(chunk)))
                .collect::<Result<Vec<_>>>()?;
            let (width, indices) = scene.accessor(&p["indices"], "SCALAR")?;
            self.triangles(&points, indices, width)?;
        }
        Ok(())
    }

    fn triangles(&mut self, points: &[Point], indices: &[u8], width: usize) -> Result<()> {
        ensure!(
            indices.len().is_multiple_of(width * 3),
            "Partial terrain triangle"
        );
        for face in indices.chunks_exact(width * 3) {
            let mut triangle = [[0.; 3]; 3];
            for (point, index) in triangle.iter_mut().zip(face.chunks_exact(width)) {
                let mut bytes = [0; 4];
                bytes[..width].copy_from_slice(index);
                *point = *points
                    .get(u32::from_le_bytes(bytes) as usize)
                    .context("Invalid terrain index")?;
            }
            self.0.push(triangle);
        }
        Ok(())
    }
}

fn position(chunk: &[u8; 12]) -> Point {
    let mut point = [0.; 3];
    for (x, bytes) in point.iter_mut().zip(chunk.as_chunks::<4>().0) {
        *x = f64::from(f32::from_le_bytes(*bytes));
    }
    point
}

fn index(value: &Value) -> Result<usize> {
    Ok(usize::try_from(
        value.as_u64().context("Expected GLB index")?,
    )?)
}

fn offset(value: &Value) -> Result<usize> {
    if value.is_null() { Ok(0) } else { index(value) }
}

struct Scene<'a> {
    doc: Value,
    data: &'a [u8],
    parents: Vec<Option<usize>>,
}

impl<'a> Scene<'a> {
    fn decode(bytes: &'a [u8]) -> Result<Self> {
        ensure!(
            bytes.get(..8) == Some(b"glTF\x02\0\0\0") && bytes.get(16..20) == Some(b"JSON"),
            "Expected glTF 2 binary"
        );
        let length = u32::from_le_bytes(bytes[12..16].try_into()?) as usize;
        let json = bytes[20..]
            .get(..length)
            .context("Truncated GLB document")?;
        let chunk = &bytes[20 + length..];
        ensure!(chunk.get(4..8) == Some(b"BIN\0"), "No GLB binary buffer");
        let size = u32::from_le_bytes(chunk[..4].try_into()?) as usize;
        let data = chunk[8..].get(..size).context("Truncated GLB buffer")?;
        let doc: Value = serde_json::from_slice(json)?;
        let parents = vec![None; doc["nodes"].as_array().context("Missing GLB nodes")?.len()];
        Ok(Self { doc, data, parents })
    }

    fn accessor(&self, id: &Value, kind: &str) -> Result<(usize, &'a [u8])> {
        let a = &self.doc["accessors"][index(id)?];
        let view = &self.doc["bufferViews"][index(&a["bufferView"])?];
        ensure!(
            a["type"] == kind && a["sparse"].is_null() && view["buffer"] == 0,
            "Expected dense GLB {kind} in the embedded buffer"
        );
        let width = match (kind, index(&a["componentType"])?) {
            ("VEC3", 5126) => 12,
            ("SCALAR", 5121) => 1,
            ("SCALAR", 5123) => 2,
            ("SCALAR", 5125) => 4,
            _ => anyhow::bail!("Unsupported ground survey attribute"),
        };
        ensure!(
            view["byteStride"].is_null() || view["byteStride"] == width,
            "Expected packed GLB data"
        );
        let size = index(&a["count"])?
            .checked_mul(width)
            .context("GLB size overflow")?;
        let bytes = self
            .data
            .get(offset(&view["byteOffset"])?..)
            .context("Invalid buffer offset")?
            .get(..index(&view["byteLength"])?)
            .context("Short GLB buffer view")?
            .get(offset(&a["byteOffset"])?..)
            .context("Invalid accessor offset")?
            .get(..size)
            .context("Short GLB accessor")?;
        Ok((width, bytes))
    }

    fn world_point(&self, id: usize, mut point: Point) -> Result<Point> {
        let mut parent = Some(id);
        while let Some(i) = parent {
            let node = &self.doc["nodes"][i];
            ensure!(
                node["matrix"].is_null(),
                "Expected decomposed survey transforms"
            );
            if let Some(scale) = node.get("scale") {
                let values: Point = serde_json::from_value(scale.clone())?;
                point = std::array::from_fn(|k| point[k] * values[k]);
            }
            if let Some(rotation) = node.get("rotation") {
                let [x, y, z, w]: [f64; 4] = serde_json::from_value(rotation.clone())?;
                let cross = |[a, b, c]: Point| [y * c - z * b, z * a - x * c, x * b - y * a];
                let uv = cross(point);
                let uuv = cross(uv);
                point = std::array::from_fn(|k| point[k] + 2. * (w * uv[k] + uuv[k]));
            }
            if let Some(translation) = node.get("translation") {
                let values: Point = serde_json::from_value(translation.clone())?;
                point = std::array::from_fn(|k| point[k] + values[k]);
            }
            parent = self.parents[i];
        }
        ensure!(
            point.iter().all(|value| value.is_finite()),
            "Invalid survey transform"
        );
        Ok(point)
    }
}

pub(super) fn read(bytes: &[u8], lights: &mut Survey) -> Result<Terrain> {
    let mut scene = Scene::decode(bytes)?;
    let roots = &scene.doc["scenes"][offset(&scene.doc["scene"])?]["nodes"];
    let mut nodes = roots
        .as_array()
        .context("Missing GLB scene")?
        .iter()
        .rev()
        .map(|id| Ok((index(id)?, None)))
        .collect::<Result<Vec<_>>>()?;
    let mut seen = vec![false; scene.parents.len()];
    let mut terrain = Terrain::default();
    while let Some((id, parent)) = nodes.pop() {
        let visited = seen.get_mut(id).context("No such GLB node")?;
        ensure!(!*visited, "Multiple parents or cycle in GLB survey");
        *visited = true;
        scene.parents[id] = parent;
        let node = &scene.doc["nodes"][id];
        let name = node["name"]
            .as_str()
            .unwrap_or_default()
            .to_ascii_lowercase();
        if let Some(children) = node["children"].as_array() {
            for child in children.iter().rev() {
                nodes.push((index(child)?, Some(id)));
            }
        }
        if name.contains("terrain") || name.contains("asphalt") {
            let mesh = &scene.doc["meshes"][index(&node["mesh"])?];
            terrain.mesh(&scene, mesh, id)?;
        }
        let light = &node["extensions"]["KHR_lights_punctual"]["light"];
        if !light.is_null() && name.contains("streetlight") {
            let bulb = &scene.doc["extensions"]["KHR_lights_punctual"]["lights"][index(light)?];
            if bulb["type"] == "spot" {
                let [x, y, z] = scene.world_point(id, [0.; 3])?;
                lights.push([x, y - 0.06, z], 0xffdeae, [0., 0.], 1.35, -1)?;
            }
        }
    }
    Ok(terrain)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pavement_above_terrain_wins_regardless_of_winding() {
        let terrain = Terrain(vec![
            [[0., 0., 0.], [1., 0., 0.], [0., 0., 1.]],
            [[0., 2., 0.], [0., 3., 1.], [1., 2., 0.]],
        ]);
        assert_eq!(terrain.height(0.2, 0.5), Some(2.5));
        assert_eq!(terrain.height(0.9, 0.5), None);
    }

    #[test]
    fn truncated_surveys_fail() {
        assert!(read(b"glTF\x02\0\0\0", &mut Survey::default()).is_err());
    }
}
