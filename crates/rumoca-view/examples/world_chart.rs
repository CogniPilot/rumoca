//! Bake small, north-up map images from the same local assets used by the viewer.
use glam::{Mat4, Vec2, Vec3, Vec4};
use gltf::{Node, Primitive, mesh::Mode};
use image::{RgbImage, RgbaImage, imageops};
use rumoca_view::chart::{LAYERS, Layer, STYLE};
use std::{
    collections::BTreeMap,
    env, fs,
    path::{Path, PathBuf},
    sync::Arc,
};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn main() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs");
    let mut count = 0;
    let args: Vec<_> = env::args().skip(1).collect();
    for layer in LAYERS {
        let (name, folder) = scene(&root, layer.world)?;
        if !args.is_empty() && !args.contains(&name) {
            continue;
        }
        let mut files = fs::read_dir(&folder)?
            .map(|f| f.map(|f| f.path()))
            .collect::<std::io::Result<Vec<_>>>()?;
        files.retain(|path| {
            path.extension().is_some_and(|s| s == "glb")
                && !path
                    .file_stem()
                    .is_some_and(|s| s.to_string_lossy().ends_with("-far"))
        });
        files.sort();
        if files.is_empty() {
            return Err(format!("Missing scene for {name}").into());
        }
        let mut chart = Chart::new(layer);
        for file in files {
            chart.add(&file)?;
        }
        let output = folder.join(layer.file);
        let image = chart.finish();
        image.save(&output)?;
        println!(
            "{name} {} x {} ({} KiB)",
            image.width(),
            image.height(),
            output.metadata()?.len() / 1024
        );
        count += 1;
    }
    if count == 0 {
        return Err("no matching worlds".into());
    }
    Ok(())
}

/// The folder name and visualization assets of the world a chart covers: the
/// one whose pack and folder spell the start of the world's qualified name.
fn scene(packs: &Path, world: &str) -> Result<(String, PathBuf)> {
    for pack in fs::read_dir(packs)? {
        let pack = pack?;
        let worlds = pack.path().join("Worlds");
        if !worlds.is_dir() {
            continue;
        }
        let pack = pack.file_name();
        for folder in fs::read_dir(worlds)? {
            let folder = folder?;
            let name = folder.file_name().to_string_lossy().into_owned();
            if world.starts_with(&format!("{}.Worlds.{name}.", pack.to_string_lossy())) {
                return Ok((name, folder.path().join("Resources/Visualization")));
            }
        }
    }
    Err(format!("No pack folder holds {world}").into())
}

struct Chart<'a> {
    layer: &'a Layer,
    scale: f32,
    image: RgbImage,
    depth: Vec<f32>,
    textures: BTreeMap<PathBuf, Arc<RgbaImage>>,
}

#[derive(Clone, Copy)]
struct Vertex {
    xy: Vec2,
    elevation: f32,
    color: Vec4,
    uv: Vec2,
}

impl<'a> Chart<'a> {
    fn new(layer: &'a Layer) -> Self {
        let span = Vec2::new(layer.east - layer.west, layer.north - layer.south);
        let resolution = if span.max_element() > 5000. {
            4096.
        } else {
            2048.
        };
        let scale = resolution / span.max_element();
        let size = (span * scale).ceil().as_uvec2();
        let image = RgbImage::from_pixel(
            size.x,
            size.y,
            image::Rgb(water().to_array().map(|v| v as u8)),
        );
        Self {
            layer,
            scale,
            image,
            textures: BTreeMap::new(),
            depth: vec![f32::NEG_INFINITY; (size.x * size.y) as usize],
        }
    }

    fn add(&mut self, path: &Path) -> Result<()> {
        let model = gltf::Gltf::open(path)?;
        let bytes = model.blob.as_deref().ok_or("GLB has no embedded data")?;
        let scene = model
            .default_scene()
            .or_else(|| model.scenes().next())
            .ok_or("GLB has no scene")?;
        let images = model
            .images()
            .map(|img| decode(img, bytes, path, &mut self.textures))
            .collect::<Result<Vec<_>>>()?;
        for node in scene.nodes() {
            self.draw_node(node, Mat4::IDENTITY, bytes, &images)?;
        }
        Ok(())
    }

    fn draw_node(
        &mut self,
        node: Node<'_>,
        parent: Mat4,
        bytes: &[u8],
        images: &[Arc<RgbaImage>],
    ) -> Result<()> {
        let matrix = parent * Mat4::from_cols_array_2d(&node.transform().matrix());
        if let Some(mesh) = node.mesh() {
            for p in mesh.primitives().filter(|p| p.mode() == Mode::Triangles) {
                self.draw_mesh(p, matrix, bytes, images)?;
            }
        }
        for child in node.children() {
            self.draw_node(child, matrix, bytes, images)?;
        }
        Ok(())
    }

    fn draw_mesh(
        &mut self,
        p: Primitive<'_>,
        matrix: Mat4,
        bytes: &[u8],
        images: &[Arc<RgbaImage>],
    ) -> Result<()> {
        let reader = p.reader(|_| Some(bytes));
        let pbr = p.material().pbr_metallic_roughness();
        let base = Vec4::from_array(pbr.base_color_factor());
        let tex = pbr.base_color_texture();
        let texture = tex
            .as_ref()
            .map(|info| bitmap(info.texture(), images))
            .transpose()?;
        let transform = tex.as_ref().and_then(|info| info.texture_transform());
        let set = transform
            .as_ref()
            .and_then(|t| t.tex_coord())
            .or_else(|| tex.as_ref().map(|info| info.tex_coord()))
            .unwrap_or(0);
        let mut uv = reader.read_tex_coords(set).map(|v| v.into_f32());
        let mut colors = reader.read_colors(0).map(|v| v.into_rgba_f32());
        let vertices: Vec<_> = reader
            .read_positions()
            .ok_or("missing position")?
            .map(|pos| {
                let point = matrix.transform_point3(pos.into());
                let xy =
                    Vec2::new(point.x - self.layer.west, self.layer.north + point.z) * self.scale;
                let color =
                    Vec4::from(colors.as_mut().and_then(Iterator::next).unwrap_or([1.; 4])) * base;
                let mut uv = Vec2::from(uv.as_mut().and_then(Iterator::next).unwrap_or([0.; 2]));
                if let Some(t) = &transform {
                    uv = Vec2::from(t.offset())
                        + Vec2::from_angle(t.rotation()).rotate(uv * Vec2::from(t.scale()));
                }
                Vertex {
                    xy,
                    elevation: point.y,
                    color,
                    uv,
                }
            })
            .collect();
        let indices: Vec<_> = reader
            .read_indices()
            .map(|v| v.into_u32().collect())
            .unwrap_or_else(|| (0..vertices.len() as u32).collect());
        for tri in indices.as_chunks::<3>().0 {
            self.triangle(tri.map(|i| vertices[i as usize]), texture);
        }
        Ok(())
    }

    fn triangle(&mut self, [a, b, c]: [Vertex; 3], texture: Option<&RgbaImage>) {
        let ab = b.xy - a.xy;
        let ac = c.xy - a.xy;
        let area = ab.perp_dot(ac);
        if area.abs() < 1e-7 {
            return;
        }
        let lo = a.xy.min(b.xy).min(c.xy).floor().as_uvec2();
        let hi = a.xy.max(b.xy).max(c.xy).ceil().as_uvec2();
        let w = self.image.width();
        let h = self.image.height();
        let shade = lighting(
            ab,
            ac,
            b.elevation - a.elevation,
            c.elevation - a.elevation,
            self.scale,
        );
        let pixels = (lo.y..hi.y.min(h)).flat_map(|y| (lo.x..hi.x.min(w)).map(move |x| (x, y)));
        for (x, y) in pixels {
            let ap = Vec2::new(x as f32 + 0.5, y as f32 + 0.5) - a.xy;
            let s = ap.perp_dot(ac) / area;
            let t = ab.perp_dot(ap) / area;
            let r = 1. - s - t;
            if s < 0. || t < 0. || r < 0. {
                continue;
            }
            let elevation = a.elevation * r + b.elevation * s + c.elevation * t;
            let depth = &mut self.depth[(y * w + x) as usize];
            if elevation < *depth {
                continue;
            }
            let color = a.color * r + b.color * s + c.color * t;
            let uv = a.uv * r + b.uv * s + c.uv * t;
            let texel = texture.map_or(Vec4::ONE, |image| sample(image, uv));
            if color.w * texel.w < 0.45 {
                continue;
            }
            *depth = elevation;
            let mut rgb =
                color.truncate().max(Vec3::ZERO).powf(1. / 2.2) * texel.truncate() * shade * 255.;
            if self.layer.bathymetry && elevation < 0. {
                let coast =
                    Vec3::new(56., 163., 175.).lerp(water(), (-elevation / 16.).clamp(0., 1.));
                rgb = rgb.lerp(coast, (0.5 - elevation * 0.08).min(1.));
            }
            self.image
                .put_pixel(x, y, image::Rgb(rgb.to_array().map(|v| v as u8)));
        }
    }

    fn finish(mut self) -> RgbImage {
        let (w, h) = self.image.dimensions();
        for (x, y, color) in self.image.enumerate_pixels_mut() {
            let height = |x, y| self.depth[(y * w + x) as usize];
            let point = height(x, y);
            // Soft contact shadows give flat-roofed structures a legible outline.
            let mut shade = 1.0;
            for d in [2, 5, 10, 16] {
                let blocked = x >= d
                    && y >= d
                    && (height(x - d, y - d) - point) * self.scale > d as f32 * 0.6;
                shade -= f32::from(u8::from(blocked)) * 0.08;
            }
            for c in &mut color.0 {
                *c = (*c as f32 * shade) as u8;
            }
        }
        let mut image = imageops::resize(&self.image, w / 2, h / 2, imageops::FilterType::Triangle);
        for c in image.as_mut() {
            *c &= 0xfc;
        }
        image
    }
}

fn decode(
    img: gltf::Image<'_>,
    data: &[u8],
    model: &Path,
    cache: &mut BTreeMap<PathBuf, Arc<RgbaImage>>,
) -> Result<Arc<RgbaImage>> {
    match img.source() {
        gltf::image::Source::View { view, .. } => {
            let bytes = &data[view.offset()..][..view.length()];
            Ok(Arc::new(image::load_from_memory(bytes)?.into_rgba8()))
        }
        gltf::image::Source::Uri { uri, .. } => {
            if Path::new(uri).file_name().and_then(|n| n.to_str()) != Some(uri) {
                return Err("expected a texture beside the GLB".into());
            }
            let path = model.with_file_name(uri);
            if let Some(found) = cache.get(&path) {
                return Ok(found.clone());
            }
            let image = Arc::new(image::open(&path)?.into_rgba8());
            cache.insert(path, image.clone());
            Ok(image)
        }
    }
}

fn bitmap<'a>(tex: gltf::Texture<'_>, images: &'a [Arc<RgbaImage>]) -> Result<&'a RgbaImage> {
    let index = tex
        .source()
        .map(|s| s.index())
        .or_else(|| {
            let source = tex.extension_value("EXT_texture_webp")?.get("source")?;
            usize::try_from(source.as_u64()?).ok()
        })
        .ok_or("missing texture source")?;
    images
        .get(index)
        .map(Arc::as_ref)
        .ok_or_else(|| "invalid texture source".into())
}

fn sample(image: &RgbaImage, uv: Vec2) -> Vec4 {
    let uv = uv - uv.floor();
    let x = (uv.x * image.width() as f32) as u32;
    let y = (uv.y * image.height() as f32) as u32;
    let pixel = image.get_pixel(x.min(image.width() - 1), y.min(image.height() - 1));
    Vec4::from(pixel.0.map(f32::from)) / 255.
}

fn water() -> Vec3 {
    Vec3::from_array([16, 8, 0].map(|bits| ((STYLE.water >> bits) & 255) as f32))
}

fn lighting(ab: Vec2, ac: Vec2, db: f32, dc: f32, scale: f32) -> f32 {
    let normal = ab
        .extend(db * scale)
        .cross(ac.extend(dc * scale))
        .normalize_or_zero();
    let sun = Vec3::new(-0.5, -0.5, 0.707);
    0.55 + 0.6 * normal.dot(sun).abs()
}
