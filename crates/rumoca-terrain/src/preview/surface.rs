//! Shared survey lattice in metres. X points east, Y is NAVD88, Z points south.

use super::{
    Region, Tile,
    glb::{push, view},
};
use crate::ground::{CELLS, MAX_LEVEL as DEPTH};
use anyhow::{Context, Result, ensure};
use image::{RgbImage, codecs::jpeg::JpegEncoder};
use serde_json::{Value, json};
use std::{fs, path::Path};

pub(super) const EXTENT: usize = CELLS << DEPTH;
pub(super) const STEP: usize = EXTENT + 1;
const SIDE: usize = CELLS + 1;
const TOP: usize = SIDE * SIDE;
const STRIDE: usize = 32;
type Pixel = [usize; 2];

impl Tile {
    // All source tiles store 65 × 65 samples even though their ground spans
    // differ. Reconcile those measurements on one finest-resolution lattice.
    fn sample_pixel(&self, i: usize) -> Pixel {
        let step = 1 << (DEPTH - self.level);
        [
            (self.x * CELLS + i % SIDE) * step,
            (self.y * CELLS + i / SIDE) * step,
        ]
    }
}

pub(super) struct Grid {
    pub(super) z: Vec<f32>,
    pub(super) size: f32,
}

impl Grid {
    pub(super) fn new(region: &Region, dir: &Path, size: f32) -> Result<Self> {
        let mut z = vec![f32::NAN; STEP * STEP];
        for tile in &region.tiles {
            let cm = fs::read(dir.join(&tile.ground))?;
            ensure!(cm.len() == TOP * 4, "Elevation field has wrong size");
            for (i, b) in cm.as_chunks::<4>().0.iter().enumerate() {
                let [x, y] = tile.sample_pixel(i);
                let h = i32::from_le_bytes(*b) as f32 * 0.01;
                let cell = &mut z[y * STEP + x];
                ensure!(
                    cell.is_nan() || *cell == h,
                    "Conflicting elevations at {x},{y}"
                );
                *cell = h;
            }
        }
        ensure!(
            z.iter().all(|h| h.is_finite()),
            "Incomplete terrain lattice"
        );
        Ok(Self { z, size })
    }

    /// Row-major north to south in absolute NAVD88 metres, for camera contact.
    pub(super) fn write_heights(&self, path: &Path) -> Result<()> {
        let bytes: Vec<_> = self.z.iter().flat_map(|z| z.to_le_bytes()).collect();
        fs::write(path, bytes)?;
        Ok(())
    }

    fn elevation(&self, [x, y]: Pixel) -> f32 {
        self.z[y * STEP + x]
    }

    /// Use the same northwest-to-southeast diagonal as every visual level.
    pub(super) fn at(&self, x: f32, z: f32) -> f32 {
        let [x, z] = [x, z].map(|p| (p / self.size + 0.5).clamp(0., 1.) * EXTENT as f32);
        let [i, j] = [x, z].map(|p| (p as usize).min(EXTENT - 1));
        let (u, v) = (x - i as f32, z - j as f32);
        let other = if u >= v { [i + 1, j] } else { [i, j + 1] };
        self.elevation([i, j]) * (1. - u.max(v))
            + self.elevation([i + 1, j + 1]) * u.min(v)
            + self.elevation(other) * (u - v).abs()
    }

    pub(super) fn position(&self, [x, y]: Pixel) -> [f32; 3] {
        let f = |i: usize| i as f32 / EXTENT as f32 - 0.5;
        [self.size * f(x), self.elevation([x, y]), self.size * f(y)]
    }
    pub(super) fn normal(&self, [x, y]: Pixel) -> [f32; 3] {
        let (w, e) = (x.saturating_sub(1), (x + 1).min(EXTENT));
        let (n, s) = (y.saturating_sub(1), (y + 1).min(EXTENT));
        let dx = (self.elevation([w, y]) - self.elevation([e, y])) * EXTENT as f32
            / (self.size * (e - w) as f32);
        let dz = (self.elevation([x, n]) - self.elevation([x, s])) * EXTENT as f32
            / (self.size * (s - n) as f32);
        let l = (dx * dx + dz * dz + 1.).sqrt();
        [dx / l, 1. / l, dz / l]
    }
}

// Detail selection changes imagery and scenery only. Child and parent meshes
// therefore meet at every lattice vertex, including along mixed-level edges.
pub(super) struct Surface {
    vertices: Vec<u8>,
    indices: Vec<u8>,
    index_size: usize,
    min: [f32; 3],
    max: [f32; 3],
}

impl Surface {
    fn new(grid: &Grid, tile: &Tile) -> Self {
        let cells = EXTENT >> tile.level;
        let origin = [tile.x * cells, tile.y * cells];
        let bounds = [origin, origin.map(|i| i + cells)];
        Self::rectangle(grid, bounds, 0., |pixel, _| {
            std::array::from_fn(|i| (pixel[i] - origin[i]) as f32 / cells as f32)
        })
    }

    /// Surface patches use the same lattice, diagonal and normals as the tile below.
    pub(super) fn rectangle(
        grid: &Grid,
        [lo, hi]: [Pixel; 2],
        lift: f32,
        uv: impl Fn(Pixel, [f32; 3]) -> [f32; 2],
    ) -> Self {
        let shape = std::array::from_fn(|i| hi[i] - lo[i]);
        Self::patch(shape, |[col, row]| {
            let pixel = [lo[0] + col, lo[1] + row];
            let mut pos = grid.position(pixel);
            pos[1] += lift;
            (pos, grid.normal(pixel), uv(pixel, pos))
        })
    }

    pub(super) fn patch(
        [width, height]: Pixel,
        mut sample: impl FnMut(Pixel) -> ([f32; 3], [f32; 3], [f32; 2]),
    ) -> Self {
        let side = width + 1;
        let count = side * (height + 1);
        // Levels 0 and 1 exceed the glTF unsigned-short index range.
        let index_size = if count > usize::from(u16::MAX) { 4 } else { 2 };
        let mut data = Self {
            vertices: Vec::with_capacity(count * STRIDE),
            indices: Vec::with_capacity(width * height * 6 * index_size),
            index_size,
            min: [f32::INFINITY; 3],
            max: [f32::NEG_INFINITY; 3],
        };
        for i in 0..count {
            let (pos, normal, tex) = sample([i % side, i / side]);
            for (axis, &value) in pos.iter().enumerate() {
                data.min[axis] = data.min[axis].min(value);
                data.max[axis] = data.max[axis].max(value);
            }
            data.vertices.extend(
                pos.into_iter()
                    .chain(normal)
                    .chain(tex)
                    .flat_map(f32::to_le_bytes),
            );
        }
        for row in 0..height {
            for col in 0..width {
                let a = row * side + col;
                data.cell(a, side);
            }
        }
        data
    }

    fn cell(&mut self, a: usize, side: usize) {
        let [b, c, d] = [a + 1, a + side + 1, a + side];
        for i in cell_faces([a, b, c, d]).into_iter().flatten() {
            self.indices
                .extend_from_slice(&(i as u32).to_le_bytes()[..self.index_size]);
        }
    }

    fn component_type(&self) -> u32 {
        if self.index_size == 2 { 5123 } else { 5125 }
    }
}

// Northwest, northeast, southeast, southwest. The shore and ground use
// the same diagonal even in cells straddling the waterline.
pub(super) fn cell_faces<T: Copy>([a, b, c, d]: [T; 4]) -> [[T; 3]; 2] {
    [[a, c, b], [a, d, c]]
}

impl Grid {
    pub(super) fn append(
        &self,
        tile: &Tile,
        photo: &[u8],
        doc: &mut Value,
        bin: &mut Vec<u8>,
    ) -> Result<()> {
        Surface::new(self, tile).append(photo, "Orthophoto", "image/jpeg", doc, bin)?;
        Ok(())
    }
}

impl Surface {
    pub(super) fn append(
        &self,
        photo: &[u8],
        name: &str,
        mime: &str,
        doc: &mut Value,
        bin: &mut Vec<u8>,
    ) -> Result<usize> {
        let image_view = view(doc, bin, photo, json!({}));
        let image = push(
            doc,
            "images",
            json!({"name":name,"mimeType":mime,"bufferView":image_view}),
        );
        let sampler = push(
            doc,
            "samplers",
            json!({"wrapS":33071,"wrapT":33071,"minFilter":9987,"magFilter":9729}),
        );
        let tex = push(doc, "textures", json!({"source":image,"sampler":sampler}));
        let material = push(
            doc,
            "materials",
            json!({
                "name":"Ground","doubleSided":true,
                "extras":{"receivesShadow":true,"castsShadow":false},
                "pbrMetallicRoughness":{"baseColorTexture":{"index":tex},"metallicFactor":0.0,"roughnessFactor":1.0}
            }),
        );
        self.append_material(material, None, doc, bin)?;
        Ok(material)
    }

    pub(super) fn append_material(
        &self,
        material: usize,
        colors: Option<&[u8]>,
        doc: &mut Value,
        bin: &mut Vec<u8>,
    ) -> Result<()> {
        let terrain = self;
        let vertex = view(
            doc,
            bin,
            &terrain.vertices,
            json!({"target":34962,"byteStride":STRIDE}),
        );
        let faces = view(doc, bin, &terrain.indices, json!({"target":34963}));
        let mut attrs = json!({});
        if let Some(bytes) = colors {
            let count = terrain.vertices.len() / STRIDE;
            ensure!(
                bytes.len() == count * 4,
                "Expected one RGBA per terrain vertex"
            );
            let color = view(doc, bin, bytes, json!({"target":34962}));
            attrs["COLOR_0"] = json!(push(
                doc,
                "accessors",
                json!({
                    "bufferView":color,"componentType":5121,"count":count,
                    "type":"VEC4","normalized":true
                })
            ));
        }
        for (name, offset, kind) in [
            ("POSITION", 0, "VEC3"),
            ("NORMAL", 12, "VEC3"),
            ("TEXCOORD_0", 24, "VEC2"),
        ] {
            let mut a = json!({"bufferView":vertex,"byteOffset":offset,"componentType":5126,"count":terrain.vertices.len()/STRIDE,"type":kind});
            if name == "POSITION" {
                a["min"] = json!(terrain.min);
                a["max"] = json!(terrain.max);
            }
            attrs[name] = json!(push(doc, "accessors", a));
        }
        let indices = push(
            doc,
            "accessors",
            json!({"bufferView":faces,"componentType":terrain.component_type(),"type":"SCALAR","count":terrain.indices.len()/terrain.index_size}),
        );
        let mesh = push(
            doc,
            "meshes",
            json!({"name":"Ground","primitives":[{"attributes":attrs,"indices":indices,"material":material}]}),
        );
        let node = push(doc, "nodes", json!({"name":"Ground","mesh":mesh}));
        let scene = doc["scenes"][0].as_object_mut().context("Missing scene")?;
        scene
            .entry("nodes")
            .or_insert_with(|| json!([]))
            .as_array_mut()
            .context("Invalid nodes")?
            .push(json!(node));
        Ok(())
    }
}

pub(super) fn jpeg(image: &RgbImage) -> Result<Vec<u8>> {
    let mut photo = Vec::new();
    JpegEncoder::new_with_quality(&mut photo, 94).encode_image(image)?;
    Ok(photo)
}

pub(super) fn tiles(dir: &Path, grid: &Grid, photo: &RgbImage) -> Result<()> {
    let count = 1 << DEPTH;
    ensure!(
        photo.width() == photo.height() && photo.width().is_multiple_of(count as u32),
        "Expected a square orthophoto with equal tiles"
    );
    let size = photo.width() / count as u32;
    for y in 0..count {
        for x in 0..count {
            let img =
                image::imageops::crop_imm(photo, x as u32 * size, y as u32 * size, size, size)
                    .to_image();
            let mut doc = json!({"asset":{"version":"2.0","copyright":"USGS and USDA NAIP imagery"},"scene":0,"scenes":[{}]});
            let mut bin = Vec::new();
            let patch = |i, j| [i * EXTENT / count, j * EXTENT / count];
            let low = patch(x, y);
            let high = patch(x + 1, y + 1);
            let surface = Surface::rectangle(grid, [low, high], 0., |ij, _| {
                std::array::from_fn(|i| (ij[i] - low[i]) as f32 / (high[i] - low[i]) as f32)
            });
            surface.append(&jpeg(&img)?, "USDA NAIP", "image/jpeg", &mut doc, &mut bin)?;
            fs::write(
                dir.join(format!("{DEPTH}-{x}-{y}.glb")),
                super::glb::encode(&mut doc, &bin)?,
            )?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn plain() -> Grid {
        Grid {
            size: EXTENT as f32,
            z: vec![200.; STEP * STEP],
        }
    }

    fn tile(level: usize, x: usize, y: usize) -> Tile {
        Tile {
            level,
            x,
            y,
            ground: String::new(),
            texture: String::new(),
            buildings: None,
        }
    }

    fn vertex(data: &Surface, i: usize) -> [f32; 8] {
        std::array::from_fn(|j| {
            let p = i * STRIDE + j * 4;
            f32::from_le_bytes(data.vertices[p..p + 4].try_into().unwrap())
        })
    }

    fn triangle(data: &Surface, i: usize) -> [usize; 3] {
        std::array::from_fn(|k| {
            let p = (3 * i + k) * data.index_size;
            let mut word = [0; 4];
            word[..data.index_size].copy_from_slice(&data.indices[p..p + data.index_size]);
            u32::from_le_bytes(word) as usize
        })
    }

    #[test]
    fn street_contact_follows_the_diagonal_and_clamps_to_the_survey() {
        let mut grid = plain();
        let center = STEP * STEP / 2;
        grid.z[center + 1] = 208.;
        grid.z[center + STEP] = 196.;
        assert_eq!(grid.at(0.75, 0.25), 204.);
        assert_eq!(grid.at(0.25, 0.75), 198.);
        assert_eq!(grid.at(0.5, 0.5), 200.);
        grid.z[0] = 187.;
        assert_eq!(grid.at(-grid.size, -grid.size), 187.);
    }

    #[test]
    fn a_parent_and_its_descendants_surface_the_same_sharp_grade() {
        let mut grid = plain();
        let (i, j) = (EXTENT / 2 + 3, EXTENT / 2 + 7);
        grid.z[j * STEP + i] = 213.;
        let expected = grid.position([i, j]);
        for level in 0..=DEPTH {
            let cells = EXTENT >> level;
            let side = cells + 1;
            let mesh = Surface::new(&grid, &tile(level, i / cells, j / cells));
            let slot = (j % cells) * side + (i % cells);
            assert_eq!(vertex(&mesh, slot)[..3], expected);
            assert_eq!(vertex(&mesh, slot)[3..6], grid.normal([i, j]));
            assert_eq!(mesh.vertices.len(), side * side * STRIDE);
            assert_eq!(triangle(&mesh, 0), [0, side + 1, 1]);
            assert_eq!(
                triangle(&mesh, 2 * cells * cells - 1),
                [side * side - side - 2, side * side - 2, side * side - 1]
            );
            assert_eq!(mesh.component_type(), if level < 2 { 5125 } else { 5123 });
        }
    }

    #[test]
    fn mixed_level_neighbors_share_even_the_intermediate_boundary_vertices() {
        let mut grid = plain();
        for i in 0..=CELLS {
            grid.z[i * STEP + EXTENT / 2] += i as f32 % 3.;
        }
        let west = Surface::new(&grid, &tile(1, 0, 0));
        let east = Surface::new(&grid, &tile(DEPTH, 4, 0));
        let side = EXTENT / 2 + 1;
        for row in 0..=CELLS {
            let a = vertex(&west, (row + 1) * side - 1);
            let b = vertex(&east, row * SIDE);
            assert_eq!(a[..6], b[..6]);
            assert_eq!([a[6], b[6]], [1., 0.]);
        }
        assert_eq!(vertex(&west, side * side - 1)[6..], [1., 1.]);
    }
}
