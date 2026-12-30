//! Attach mapped public names to the projected building fronts. All lettering
//! shares one texture, regardless of how many businesses occupy a block.
use super::{glb, surface::Grid, trees};
use crate::{
    mesh::Mesh,
    rules::{facade_marquee, facade_storefront, facade_vestibule},
};
use ab_glyph::FontRef;
use anyhow::{Result, ensure};
use atlas::Atlas;
use glam::{Vec2, Vec3};
use serde::Deserialize;
use serde_json::json;
use std::{fs, path::Path};
mod atlas;
mod mapped;
pub(super) use mapped::Mapped;

#[derive(Deserialize)]
struct Label {
    name: String,
    program: u8,
    position: Option<[f32; 2]>,
}

#[derive(Deserialize)]
struct Frontage {
    outline: Vec<[f32; 2]>,
    base: f32,
    height: f32,
    street: Option<[f32; 2]>,
    #[serde(default)]
    labels: Vec<Label>,
}

pub(super) struct Board {
    origin: Vec3,
    right: Vec3,
    out: Vec3,
    level: f32,
    width: f32,
    height: f32,
    depth: f32,
    title: String,
    cinema: f32,
}

impl Frontage {
    fn signs(&self) -> Vec<Board> {
        let edges = || {
            self.outline
                .iter()
                .zip(self.outline.iter().cycle().skip(1))
                .map(|(&a, &b)| (Vec2::from(a), Vec2::from(b)))
        };
        let reverse = edges().map(|(a, b)| a.perp_dot(b)).sum::<f32>() < 0.;
        let mut placed: Vec<Board> = Vec::new();
        for label in &self.labels {
            if label.name.is_empty()
                || label.program < 2
                || placed
                    .iter()
                    .any(|b| b.title.eq_ignore_ascii_case(&label.name))
            {
                continue;
            }
            let candidate = edges()
                .filter_map(|(a, b)| {
                    let (a, b) = [(a, b), (b, a)][usize::from(reverse)];
                    let (score, b) = self.board(a, b, label)?;
                    let clear = b.clear(&placed);
                    clear.then_some((score, b))
                })
                .min_by(|a, b| a.0.total_cmp(&b.0));
            if let Some((_, board)) = candidate {
                placed.push(board);
            }
        }
        placed
    }

    fn board(&self, a: Vec2, b: Vec2, label: &Label) -> Option<(f32, Board)> {
        let dir = (b - a).try_normalize()?;
        let out = -dir.perp();
        let target = Vec2::from(label.position.or(self.street)?) - a;
        let cinema = f32::from(label.program == 3);
        let [eligible, score, x, width, height, level, depth] = facade_storefront::evaluate(
            [
                cinema,
                label.name.chars().count() as f32,
                a.distance(b),
                self.height,
                dir.dot(target),
                out.dot(target),
                f32::from(label.position.is_some()),
            ]
            .map(f64::from),
        )
        .map(|v| v as f32);
        if eligible <= 0. {
            return None;
        }
        Some((
            score,
            Board {
                origin: (a + dir * x).extend(self.base),
                right: dir.extend(0.),
                out: out.extend(0.),
                level,
                width,
                height,
                depth,
                cinema,
                title: if cinema > 0. {
                    label.name.to_uppercase()
                } else {
                    label.name.clone()
                },
            },
        ))
    }
}

const W: u32 = 512;
const H: u32 = 96;
const COLS: u32 = 4;

impl Board {
    pub(super) fn station(
        name: &str,
        origin: Vec3,
        right: Vec2,
        level: f32,
        width: f32,
        height: f32,
    ) -> Self {
        Self {
            origin,
            right: right.extend(0.),
            out: (-right.perp()).extend(0.),
            level,
            width,
            height,
            depth: 0.16,
            title: name.to_uppercase(),
            cinema: 0.,
        }
    }

    fn clear(&self, placed: &[Board]) -> bool {
        placed
            .iter()
            .all(|other| other.origin.distance(self.origin) > (self.width + other.width) / 2. + 0.2)
    }

    fn mount(&self, metal: &mut Mesh, lights: &mut Mesh) -> Vec<[f32; 7]> {
        let mut solids = Vec::new();
        let yaw = self.right.y.atan2(self.right.x);
        let part = |i: usize| {
            facade_marquee::evaluate(
                [
                    self.cinema,
                    self.width,
                    self.height,
                    self.depth,
                    self.level,
                    i as f32,
                ]
                .map(f64::from),
            )
            .map(|v| v as f32)
        };
        let doors = |i: usize| {
            facade_vestibule::evaluate(
                [self.cinema, self.width, self.level, i as f32].map(f64::from),
            )
            .map(|v| v as f32)
        };
        let parts = (1..=part(1)[0] as usize).map(part);
        for [_, x, y, z, dx, dy, dz, r, g, b, emission] in
            parts.chain((1..=doors(1)[0] as usize).map(doors))
        {
            let center = self.origin + self.right * x + self.out * y + Vec3::Z * z;
            let axes = [self.right * dx, -self.out * dy, Vec3::Z * dz].map(|v| v * 0.5);
            solids.push([center.x, center.y, center.z, dx / 2., dy / 2., dz / 2., yaw]);
            let mesh = if emission > 0. {
                &mut *lights
            } else {
                &mut *metal
            };
            mesh.block([r, g, b], center, axes);
        }
        solids
    }
    fn face(&self, mesh: &mut Mesh, uv: &mut Vec<u8>, at: [u32; 2], rows: u32) {
        let origin = self.origin + self.out * (self.depth + 0.012) + Vec3::Z * self.level;
        let corner = |u: f32, v: f32| {
            origin + self.right * ((u - 0.5) * self.width) + Vec3::Z * (self.height * v)
        };
        for indices in [[0, 1, 3], [0, 3, 2]] {
            let points = indices.map(|i| {
                let (u, v) = ((i % 2) as f32, (i / 2) as f32);
                let s = (at[0] as f32 + 2. + (W - 4) as f32 * u) / (W * COLS) as f32;
                let t = (at[1] as f32 + 3. + (H - 6) as f32 * (1. - v)) / (H * rows) as f32;
                uv.extend([s, t].into_iter().flat_map(f32::to_le_bytes));
                corner(u, v).to_array()
            });
            mesh.tri([1.; 3], points);
        }
    }
}

pub(super) fn export(
    source: &Path,
    path: &Path,
    stems: &mut Vec<[f32; 5]>,
    grid: &Grid,
    extra: Vec<Board>,
) -> Result<()> {
    let fronts: Vec<Frontage> = serde_json::from_slice(&fs::read(source)?)?;
    let boards = fronts
        .iter()
        .flat_map(Frontage::signs)
        .chain(extra)
        .collect::<Vec<_>>();
    if boards.is_empty() {
        return Ok(());
    }
    let bytes = render(&boards, false, |parts| {
        trees::clear_structures(stems, grid, parts)
    })?;
    fs::write(path, bytes)?;
    eprintln!("{} public storefronts", boards.len());
    Ok(())
}

fn render(boards: &[Board], stream: bool, mut solids: impl FnMut(&[[f32; 7]])) -> Result<Vec<u8>> {
    let rows = (boards.len() as u32).div_ceil(COLS);
    ensure!(rows * H <= 8192, "Storefront names exceed one atlas");
    let mut atlas = Atlas::new(rows, stream);
    let font = FontRef::try_from_slice(include_bytes!(
        "../../../../assets/fonts/LiberationSans-Regular.ttf"
    ))?;
    let (mut metal, mut lamps, mut panels) = (Mesh::default(), Mesh::default(), Mesh::default());
    let mut uv = Vec::new();
    for (j, b) in boards.iter().enumerate() {
        let origin = [j as u32 % COLS * W, j as u32 / COLS * H];
        let parts = b.mount(&mut metal, &mut lamps);
        solids(&parts);
        atlas.paint(&font, b, origin);
        b.face(&mut panels, &mut uv, origin, rows);
    }
    let mut doc = json!({"asset":{"version":"2.0","copyright":"© OpenStreetMap contributors, ODbL 1.0"},
        "scene":0,"scenes":[{"nodes":[0]}],"nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
    let mut bytes = Vec::new();
    panels.append_solid(&mut doc, &mut bytes, "Shop signs");
    metal.append_solid(&mut doc, &mut bytes, "Shop awnings");
    lamps.append_solid(&mut doc, &mut bytes, "Marquee lamps");
    if !doc["materials"][2].is_null() {
        doc["materials"][2]["emissiveFactor"] = json!([1., 0.72, 0.25]);
    }
    let view = glb::view(&mut doc, &mut bytes, &uv, json!({"target":34962}));
    let accessor = glb::push(
        &mut doc,
        "accessors",
        json!({"bufferView":view,
        "componentType":5126,"count":uv.len()/8,"type":"VEC2"}),
    );
    doc["meshes"][0]["primitives"][0]["attributes"]["TEXCOORD_0"] = json!(accessor);
    let png = atlas.png()?;
    let img = glb::view(&mut doc, &mut bytes, &png, json!({}));
    doc["images"] = json!([{"bufferView":img,"mimeType":"image/png"}]);
    doc["textures"] = json!([{"source":0}]);
    doc["materials"][0]["pbrMetallicRoughness"]["baseColorTexture"] = json!({"index":0});
    doc["materials"][0]["emissiveTexture"] = json!({"index":0});
    doc["materials"][0]["emissiveFactor"] = json!([0.56, 0.48, 0.43]);
    glb::encode(&mut doc, &bytes)
}

#[test]
fn rotated_theater_clears_its_steps_and_overhanging_foliage() {
    use super::surface::STEP;
    let grid = Grid {
        size: 200.,
        z: vec![10.; STEP * STEP],
    };
    let front = Frontage {
        outline: vec![[0., -10.], [0., 10.], [-20., 10.], [-20., -10.]],
        base: 10.,
        height: 8.,
        street: Some([5., 0.]),
        labels: vec![Label {
            name: "Theater".into(),
            program: 3,
            position: None,
        }],
    };
    let board = front.signs().pop().unwrap();
    let parts = board.mount(&mut Mesh::default(), &mut Mesh::default());
    let step = [2.8, 0., 10., 0.7, 2.5];
    let canopy = [3.5, 0., 10., 1.5, 8.];
    let low = [3.5, 0., 10., 1.5, 2.];
    let beside = [1., board.width / 2. + 2., 10., 1., 7.];
    let mut stems = vec![step, canopy, low, beside];
    trees::clear_structures(&mut stems, &grid, &parts);
    assert_eq!(stems, [low, beside]);
}
