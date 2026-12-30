//! Bake measured crowns as spatial batches of reusable, unit-sized glTF meshes.
use super::glb::{encode, push, view};
use crate::rules::{tree_growth, tree_leaf};
use anyhow::{Result, ensure};
use glam::{Quat, Vec3, vec3};
use image::{
    ExtendedColorType, GrayImage, ImageEncoder, ImageFormat, codecs::png::PngEncoder, imageops,
};
use serde_json::{Value, json};
use std::{collections::BTreeMap, f32::consts::TAU, fs, path::Path};

const FORMS: usize = 4;
const BARK: &[u8] = include_bytes!("../../assets/bark.jpg");
const TRUNK_SIDES: u16 = 9;

struct Seed(u32);
impl Seed {
    fn next(&mut self) -> f32 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 17;
        self.0 ^= self.0 << 5;
        (self.0 >> 8) as f32 / 16_777_216.
    }

    fn range(&mut self, lo: f32, hi: f32) -> f32 {
        lo + (hi - lo) * self.next()
    }
}

fn polar(theta: f32) -> Vec3 {
    let (s, c) = theta.sin_cos();
    vec3(c, 0., s)
}

const W: i32 = 256;

fn paint_leaf(pix: &mut [u8], rng: &mut Seed) {
    let (xc, yc) = (
        rng.range(0., W as f32) as i32,
        rng.range(0., W as f32) as i32,
    );
    let (s, c) = rng.range(0., TAU).sin_cos();
    let a = rng.range(3., 7.);
    let b = a * rng.range(0.32, 0.74);
    let light = rng.range(142., 248.);
    for y in -8..=8 {
        for x in -8..=8 {
            let u = (c * x as f32 - s * y as f32) / a;
            let f = (s * x as f32 + c * y as f32) / b;
            let dist = u * u + f * f + 0.33 * (f * u).abs();
            if dist > 1. {
                continue;
            }
            let i = (4 * ((x + xc).rem_euclid(W) + W * (y + yc).rem_euclid(W))) as usize;
            let tone = light * (1. + f * 0.12 - u * 0.04 + if f.abs() < 0.11 { 0.10 } else { 0. });
            pix[i..i + 4].copy_from_slice(&[
                (tone * 0.995) as u8,
                tone as u8,
                (tone * 0.89) as u8,
                255,
            ]);
        }
    }
}

// Seamless cutout for the clustered foliage.
fn leaf_cover() -> Result<Vec<u8>> {
    let mut rng = Seed(87_791);
    let mut pix = [121u8, 140, 110, 0].repeat((W * W) as usize);
    for _ in 0..2150 {
        paint_leaf(&mut pix, &mut rng);
    }
    let mut png = Vec::new();
    PngEncoder::new(&mut png).write_image(&pix, W as u32, W as u32, ExtendedColorType::Rgba8)?;
    Ok(png)
}

fn needles(detail: bool) -> Result<Vec<u8>> {
    let mut pixels = Vec::with_capacity((4 * W * W) as usize);
    for i in 0..W * W {
        let [u, v] = [i % W, i / W].map(|k| (f64::from(k) + 0.5) / f64::from(W));
        let rgba = crate::rules::tree_needles::evaluate([u, v, f64::from(detail)]);
        pixels.extend(rgba.map(|c| (255. * c).round() as u8));
    }
    let mut png = Vec::new();
    PngEncoder::new(&mut png).write_image(&pixels, W as u32, W as u32, ExtendedColorType::Rgba8)?;
    Ok(png)
}

fn sprig() -> Result<Vec<u8>> {
    let mut pixels = Vec::new();
    for i in 0..W * W {
        let u = (f64::from(i % W) + 0.5) / f64::from(W);
        let v = (f64::from(i / W) + 0.5) / f64::from(W);
        let mut rgba = [170, 185, 110, 0];
        for leaf in 0..7 {
            let [alpha, r, g, b] = tree_leaf::evaluate([u, v, leaf as f64]);
            if alpha > 0. {
                rgba = [r, g, b, alpha].map(|p| (255. * p).round() as u8);
                break;
            }
        }
        pixels.extend(rgba);
    }
    let mut png = Vec::new();
    PngEncoder::new(&mut png).write_image(&pixels, W as u32, W as u32, ExtendedColorType::Rgba8)?;
    Ok(png)
}

// Use periodic samples for the Sobel gradients across the wrap of the trunk.
fn relief(image: &GrayImage, x: u32, y: u32) -> ([u8; 3], [u8; 3]) {
    let (w, h) = image.dimensions();
    let sample = |i, j| f32::from(image.get_pixel((x + w + i - 1) % w, (y + h + j - 1) % h)[0]);
    let du = (sample(0, 0) - sample(2, 0))
        + 2. * (sample(0, 1) - sample(2, 1))
        + (sample(0, 2) - sample(2, 2));
    let dv = (sample(0, 0) - sample(0, 2))
        + 2. * (sample(1, 0) - sample(1, 2))
        + (sample(2, 0) - sample(2, 2));
    let slope = |d: f32| (d / 18.).round() / 32.;
    let n = vec3(slope(du), slope(dv), 1.).normalize();
    let normal = n.to_array().map(|c| ((c + 1.) * 127.5).round() as u8);
    // Lighter ridges reflect more directionally than deep crevices.
    let rough = (60. - sample(1, 1) * 0.056).round() as u8 * 4;
    (normal, [255, rough, 0])
}

pub(super) fn detail_maps(jpeg: &[u8]) -> Result<[Vec<u8>; 2]> {
    const SIDE: u32 = 512;
    let source = image::load_from_memory_with_format(jpeg, ImageFormat::Jpeg)?.into_luma8();
    let height = imageops::resize(&source, SIDE, SIDE, imageops::FilterType::Triangle);
    let mut data = [Vec::new(), Vec::new()];
    for (x, y, _) in height.enumerate_pixels() {
        let (normal, roughness) = relief(&height, x, y);
        data[0].extend(normal);
        data[1].extend(roughness);
    }
    let mut maps = [Vec::new(), Vec::new()];
    for (out, raw) in maps.iter_mut().zip(data) {
        PngEncoder::new(out).write_image(&raw, SIDE, SIDE, ExtendedColorType::Rgb8)?;
    }
    Ok(maps)
}

#[derive(Default)]
struct Tree {
    pos: Vec<[f32; 3]>,
    normal: Vec<[f32; 3]>,
    tangent: Vec<[f32; 4]>,
    color: Vec<[f32; 3]>,
    uv: Vec<[f32; 2]>,
    index: Vec<u16>,
    wood: Vec<u16>,
}

/// Conservative radial reach of the leaning lower stem, including its flare.
pub(super) fn stem_clearance(crown_radius: f32) -> f32 {
    0.15 * crown_radius + 0.08
}

pub(super) fn clear_structures(
    trees: &mut Vec<[f32; 5]>,
    grid: &super::surface::Grid,
    solids: &[[f32; 7]],
) {
    for &[east, north, up, half_x, half_y, half_z, yaw] in solids {
        let (v, u) = yaw.sin_cos();
        let extent = half_x + half_y;
        trees.retain(|&[x, y, _, radius, height]| {
            let (dx, dy) = (x - east, y - north);
            if dx.abs().max(dy.abs()) > extent + radius.max(stem_clearance(radius)) {
                return true;
            }
            let [overlaps] = crate::rules::tree_clearance::evaluate(
                [
                    dx * u + dy * v,
                    dy * u - dx * v,
                    half_x,
                    half_y,
                    up - half_z,
                    up + half_z,
                    grid.at(x, -y),
                    height,
                    radius,
                ]
                .map(f64::from),
            );
            overlaps < 0.5
        });
    }
}

#[test]
fn rotated_span_allows_low_growth_but_rejects_crowns_at_deck_height() {
    use super::surface::{Grid, STEP};
    let grid = Grid {
        size: 200.,
        z: vec![2.; STEP * STEP],
    };
    let low = [0., 3., 99., 1., 3.];
    let side = [2.51, 3., 99., 1., 9.];
    let mut trees = vec![low, side, [2.49, 3., 99., 1., 9.], [0., 4., 99., 1., 10.]];
    clear_structures(&mut trees, &grid, &[[0., 0., 10., 5., 1.5, 0.5, TAU / 4.]]);
    assert_eq!(trees, [low, side]);
}

impl Tree {
    fn vertex(&mut self, p: Vec3, n: Vec3, c: Vec3, uv: [f32; 2]) -> u16 {
        debug_assert!(n.is_finite() && (n.length_squared() - 1.).abs() < 0.001);
        let id = self.pos.len() as u16;
        self.pos.push(p.to_array());
        self.normal.push(n.to_array());
        self.tangent
            .push(n.any_orthonormal_vector().extend(1.).to_array());
        self.color.push(c.to_array());
        self.uv.push(uv);
        id
    }

    fn tri(&mut self, a: u16, b: u16, c: u16) {
        let [p, q, r] = [a, b, c].map(|i| Vec3::from(self.pos[i as usize]));
        let n = (q - p).cross(r - p);
        debug_assert!(n.length_squared() > 1e-15);
        let avg = [a, b, c]
            .map(|i| Vec3::from(self.normal[i as usize]))
            .into_iter()
            .sum::<Vec3>();
        self.index.extend(if n.dot(avg) > 0. {
            [a, b, c]
        } else {
            [a, c, b]
        });
    }

    // Use one frame for the whole limb so neither UVs nor ring vertices
    // disconnect where the stem bends. V decreases towards the crown.
    fn tube(&mut self, rings: &[(Vec3, f32)], sides: u16) {
        let d = (rings.last().unwrap().0 - rings[0].0).normalize();
        let u = d.any_orthonormal_vector();
        let w = u.cross(d);
        let repeat = (1. + 2. * d.y.abs()) / (TAU * rings[0].1);
        let mut v = 1.;
        for (j, &(center, r)) in rings.iter().enumerate() {
            let (a, r0) = rings[j.saturating_sub(1)];
            let (b, r1) = rings[(j + 1).min(rings.len() - 1)];
            v -= center.distance(a) * repeat;
            let first = self.pos.len() as u16;
            for i in 0..=sides {
                let (s, c) = (TAU * f32::from(i % sides) / f32::from(sides)).sin_cos();
                let radial = u * c + w * s;
                let t = w * c - u * s;
                let n = (b - a + radial * (r1 - r0)).cross(t).normalize();
                let uv = [f32::from(i) / f32::from(sides), v];
                let id = self.vertex(center + radial * r, n, Vec3::ONE, uv);
                self.tangent[id as usize] = t.extend(1.).to_array();
            }
            if j == 0 {
                continue;
            }
            for i in 0..sides {
                let hi = first + i;
                let lo = hi - sides - 1;
                self.wood.extend([lo, hi, lo + 1, lo + 1, hi, hi + 1]);
            }
        }
    }

    // Two staggered pentagons between the poles form an irregular icosahedron.
    fn lobe(&mut self, center: Vec3, r: Vec3, tint: Vec3, rng: &mut Seed) {
        let phase = rng.range(0., TAU);
        let offset = rng.next();
        let mut points = [[0u16; 6]; 2];
        let mut make = |tree: &mut Tree, x: usize, y: usize| {
            let up = [1., 0.4472136, -0.4472136, -1.][y];
            let u = (x as f32 + [0.5, 0., 0.5, 1.][y]) / 5.;
            let dir = polar(phase + TAU * u) * (1f32 - up * up).sqrt() + Vec3::Y * up;
            let shaper = if y == 0 || y == 3 {
                1.
            } else {
                rng.range(0.84, 1.14)
            };
            let p = center + r * dir * shaper;
            let vr = (dir / r).normalize();
            let light =
                (0.8 + 0.31 * up + 0.12 * dir.dot(center.with_y(0.))) * rng.range(0.83, 1.13);
            tree.vertex(p, vr, tint * light, [u + offset, y as f32 / 3.])
        };
        for (j, row) in points.iter_mut().enumerate() {
            for (i, index) in row.iter_mut().take(5).enumerate() {
                *index = make(self, i, j + 1);
            }
        }
        for row in &mut points {
            let ix = row[0] as usize;
            let [u, v] = self.uv[ix];
            row[5] = self.vertex(
                Vec3::from(self.pos[ix]),
                Vec3::from(self.normal[ix]),
                Vec3::from(self.color[ix]),
                [u + 1., v],
            );
        }

        let [a, b] = points;
        for i in 0..5 {
            let (top, bottom) = (make(self, i, 0), make(self, i, 3));
            self.tri(top, a[i], a[i + 1]);
            self.tri(a[i], a[i + 1], b[i]);
            self.tri(a[i + 1], b[i], b[i + 1]);
            self.tri(b[i], b[i + 1], bottom);
        }
    }

    fn spray(&mut self, row: [f32; 19]) {
        let base = Vec3::from_slice(&row[11..]);
        let axis = polar(row[14]);
        let (s, c) = row[15].sin_cos();
        let across = axis.cross(Vec3::Y) * (0.5 * row[17]);
        let tip = base + (axis * c + Vec3::Y * (s * 0.34)) * row[16];
        let normal = across.cross(tip - base).normalize();
        let tint = vec3(0.236, 0.397, 0.136) * row[18];
        let a = self.vertex(base - across, normal, tint, [0., 1.]);
        let b = self.vertex(base + across, normal, tint, [1., 1.]);
        let c = self.vertex(tip + across, normal, tint, [1., 0.]);
        let d = self.vertex(tip - across, normal, tint, [0., 0.]);
        self.tri(a, b, c);
        self.tri(c, d, a);
    }

    fn branches(&mut self, variant: usize, stem: Vec3, trunk: f32) {
        let growth = |i: usize, j: usize, k: usize, l: usize| {
            tree_growth::evaluate([variant, i, j, k, l].map(|v| v as f64)).map(|v| v as f32)
        };
        let [limbs, forks, buds, sprays, ..] = growth(0, 0, 0, 0).map(|v| v as usize);
        for index in 0..limbs * forks * buds * sprays {
            let limb = index / (forks * buds * sprays);
            let fork = index / (buds * sprays) % forks;
            let bud = index / sprays % buds;
            let spray = index % sprays;
            let row = growth(limb, fork, bud, spray);
            let tip = Vec3::from_slice(&row[5..]);
            let branch = Vec3::from_slice(&row[8..]);
            if spray == 0 && bud == 0 && fork == 0 {
                let join = stem.lerp(Vec3::Y * 0.68, row[4]);
                self.tube(&[(join, trunk * 0.39), (tip, 0.013)], 6);
            }
            if spray == 0 && bud == 0 {
                self.tube(&[(tip, 0.012), (branch, 0.006)], 4);
            }
            if spray == 0 {
                self.tube(
                    &[(branch, 0.006), (Vec3::from_slice(&row[11..]), 0.0018)],
                    3,
                );
            }
            self.spray(row);
        }
    }

    // Taper the spray out from the stem to an individual shoot. The ridge
    // lies above the limb and the skirt hangs below it on the outer half.
    fn conifer_cluster(&mut self, base: Vec3, axis: Vec3, tint: Vec3, row: &[f32; 22]) {
        let [spread, rise, skirt, sweep] = [row[5], row[6], row[7], row[8]];
        let [.., shoulder, crest, overhang, underside] = *row;
        let side = axis.cross(Vec3::Y).normalize();
        let center = base + axis * 0.5 + side * sweep;
        let out = axis.with_y(0.).normalize();
        let shadow = tint * underside;
        let root = self.vertex(base, -out, shadow, [0.5, 1.]);
        let tip = self.vertex(base + axis, out, tint, [0.5, 0.]);
        let left = self.vertex(center - side * spread, -side, tint, [0., 0.5]);
        let right = self.vertex(center + side * spread, side, tint, [1., 0.5]);
        let top = base + shoulder * axis + Vec3::Y * rise;
        let hook = base + crest * axis + side * sweep + Vec3::Y * overhang;
        let crown = self.vertex(top, (out + Vec3::Y).normalize(), tint, [0.5, 1. - shoulder]);
        let hook = self.vertex(hook, (out + Vec3::Y).normalize(), tint, [0.5, 1. - crest]);
        let bottom = self.vertex(center - Vec3::Y * skirt, -Vec3::Y, shadow, [0.5, 0.4]);
        for a in [left, right] {
            self.tri(root, a, crown);
            self.tri(crown, a, hook);
            self.tri(hook, a, tip);
            self.tri(root, a, bottom);
            self.tri(bottom, a, tip);
        }
    }

    fn conifer_bud(&mut self, base: Vec3, axis: Vec3, tint: Vec3, row: [f32; 22]) {
        let [.., offset, bearing, length, width, lift, _, _, _, _] = row;
        let root = base + offset * axis;
        let dir = polar(bearing);
        let side = dir.cross(Vec3::Y) * (width * 0.5);
        let tip = root + dir * length + Vec3::Y * lift;
        let n = side.cross(tip - root).normalize();
        let a = self.vertex(root - side, n, tint, [0., 1.]);
        let b = self.vertex(root + side, n, tint, [1., 1.]);
        let c = self.vertex(tip + side, n, tint, [1., 0.]);
        let d = self.vertex(tip - side, n, tint, [0., 0.]);
        self.tri(a, b, c);
        self.tri(c, d, a);
    }

    fn conifer(species: usize, form: usize, near: bool) -> Self {
        let sample = |i: usize, j: usize| {
            crate::rules::tree_conifer::evaluate([species as f64, form as f64, i as f64, j as f64])
                .map(|v| v as f32)
        };
        let mut tree = Self::default();
        tree.tube(
            &[
                (-Vec3::Y * 0.075, 0.071),
                (Vec3::Y * 0.5, 0.039),
                (Vec3::Y, 0.006),
            ],
            TRUNK_SIDES,
        );
        for i in (0..sample(0, 0)[0] as usize).step_by(if near { 1 } else { 2 }) {
            let row = sample(i, 0);
            let [
                _,
                level,
                radius,
                bearing,
                drop,
                _,
                _,
                _,
                _,
                red,
                green,
                blue,
                buds,
                ..,
            ] = row;
            let tint = vec3(red, green, blue);
            let b = Vec3::Y * level;
            let axis = polar(bearing) * radius - Vec3::Y * drop;
            if !near {
                tree.conifer_cluster(b, axis, tint, &row);
                continue;
            }
            tree.tube(&[(b, 0.012), (b + axis, 0.0025)], 5);
            for j in 0..buds as usize {
                tree.conifer_bud(b, axis, tint, sample(i, j));
            }
        }
        tree.normalize();
        tree
    }

    fn shape(variant: usize, detailed: bool) -> Self {
        let mut tree = Self::default();
        let mut rng = Seed(7_721_389 * (variant as u32 + 1));
        let stem = vec3(rng.range(-0.036, 0.036), 0.26, rng.range(-0.046, 0.046));
        let trunk = [0.05, 0.044, 0.052, 0.064][variant];
        tree.tube(
            &[
                (-Vec3::Y * 0.075, trunk * 1.34),
                (Vec3::Y * 0.012, trunk * 1.29),
                (stem * 0.34, trunk * 1.09),
                (stem, trunk),
                (Vec3::Y * 0.68, trunk * 0.28),
            ],
            TRUNK_SIDES,
        );
        if detailed {
            tree.branches(variant, stem, trunk);
        } else {
            tree.clusters(variant, stem, trunk, &mut rng);
        }
        tree.normalize();
        tree
    }

    fn clusters(&mut self, variant: usize, stem: Vec3, trunk: f32, rng: &mut Seed) {
        let green = vec3(0.203, 0.336, 0.109);
        let depth = [0.56, 0.72, 0.65, 0.48][variant];
        let middle = vec3(0., 1. - depth * 0.51, 0.);
        let base = green * 0.54;
        self.lobe(middle, vec3(0.59, depth * 0.42, 0.61), base, rng);
        let phase = rng.range(0., TAU);
        for j in 0..13 {
            let f = (j as f32 + 0.6) / 13.;
            let angle = j as f32 * 2.399_963 + phase + rng.range(-0.13, 0.13);
            let mut radius = (1. - (1. - 1.93 * f).powi(2)).sqrt();
            radius *= match variant {
                0 => 1.06 - 0.08 * f,
                1 => 0.76 + f * 0.28,
                2 => 1.28 - 0.54 * f,
                _ => 1.,
            };
            let center = polar(angle) * (radius * rng.range(0.53, 0.74))
                + Vec3::Y * (1. - depth * (0.17 + 0.65 * f) + rng.range(-0.032, 0.032));
            let size = rng.range(0.34, 0.49);
            let r = vec3(
                size,
                depth * rng.range(0.22, 0.33),
                size * rng.range(0.88, 1.09),
            );
            if j >= 5 {
                let base = stem.lerp(Vec3::Y * 0.68, (1. - f) * 0.83);
                self.tube(&[(base, trunk * rng.range(0.37, 0.58)), (center, 0.006)], 4);
            }
            let tint = green * rng.range(0.76, 1.20) * (1.15 - f * 0.27);
            self.lobe(center, r, tint, rng);
        }
    }
    fn normalize(&mut self) {
        // Instance scale encodes the measured radius and height directly.
        let radius = self
            .pos
            .iter()
            .map(|[x, _, z]| x.hypot(*z))
            .fold(0., f32::max);
        let height = self.pos.iter().map(|p| p[1]).fold(0., f32::max);
        let factor = vec3(radius, height, radius);
        for (p, n) in self.pos.iter_mut().zip(&mut self.normal) {
            *p = (Vec3::from(*p) / factor).to_array();
            *n = (Vec3::from(*n) * factor).normalize().to_array();
        }
        for t in &mut self.tangent {
            *t = (Vec3::from_slice(t) / factor)
                .normalize()
                .extend(t[3])
                .to_array();
        }
    }
}

#[derive(Default)]
struct Instances {
    translations: Vec<[f32; 3]>,
    rotations: Vec<[f32; 4]>,
    scales: Vec<[f32; 3]>,
    colors: Vec<[f32; 3]>,
}

type BatchId = (i32, i32, usize);

fn batches(records: &[[f32; 5]]) -> Result<BTreeMap<BatchId, Instances>> {
    // Split on half-kilometre cells so off-screen stands can be culled independently.
    let cell = |coord: f32| (coord / 500.).floor() as i32;
    let mut groups = BTreeMap::<BatchId, Instances>::new();
    for &[east, north, base, radius, height] in records {
        ensure!(
            [east, north, base, radius, height]
                .into_iter()
                .all(f32::is_finite)
                && radius > 0.
                && height > 0.,
            "Invalid crown at {east}, {north}"
        );
        let seed = east.to_bits().wrapping_mul(0x8da6_b343)
            ^ north.to_bits().rotate_left(13)
            ^ height.to_bits();
        let mut rng = Seed(seed | 1);
        let shape = (rng.next() * FORMS as f32) as usize;
        let row = groups.entry((cell(east), cell(-north), shape)).or_default();
        let tint =
            vec3(0.50, 0.75, 1.).lerp(vec3(1., 0.94, 0.46), rng.next()) * rng.range(0.57, 1.0);
        row.translations.push([east, base, -north]);
        row.rotations
            .push(Quat::from_rotation_y(rng.next() * TAU).to_array());
        row.scales.push([radius, height, radius]);
        row.colors.push(tint.to_array());
    }
    Ok(groups)
}

struct Forest {
    doc: Value,
    bin: Vec<u8>,
}

impl Forest {
    fn vectors<const N: usize>(&mut self, rows: &[[f32; N]], vertex: bool) -> usize {
        let mut min = [f32::INFINITY; N];
        let mut max = [f32::NEG_INFINITY; N];
        let mut bytes = Vec::with_capacity(std::mem::size_of_val(rows));
        for row in rows {
            for (i, &f) in row.iter().enumerate() {
                min[i] = min[i].min(f);
                max[i] = max[i].max(f);
                bytes.extend_from_slice(&f.to_le_bytes());
            }
        }
        let target = if vertex {
            json!({"target":34962})
        } else {
            json!({})
        };
        let id = view(&mut self.doc, &mut self.bin, &bytes, target);
        push(
            &mut self.doc,
            "accessors",
            json!({
                "bufferView": id, "componentType": 5126, "type": format!("VEC{N}"),
                "count": rows.len(), "min": min.as_slice(), "max": max.as_slice()
            }),
        )
    }

    fn mesh(&mut self, variant: usize, detailed: bool) {
        let species = variant / FORMS;
        let tree = if species == 0 {
            Tree::shape(variant, detailed)
        } else {
            Tree::conifer(species, variant % FORMS, detailed)
        };
        let material = if detailed { 2 } else { 0 };
        let mut attrs = json!({
            "POSITION": self.vectors(&tree.pos, true),
            "NORMAL": self.vectors(&tree.normal, true),
            "COLOR_0": self.vectors(&tree.color, true),
            "TEXCOORD_0": self.vectors(&tree.uv, true)
        });
        self.part(
            &attrs,
            &tree.index,
            if species > 0 {
                4 + usize::from(detailed)
            } else {
                material
            },
            format!("Canopy {variant}"),
        );
        attrs["TANGENT"] = json!(self.vectors(&tree.tangent, true));
        self.part(&attrs, &tree.wood, material + 1, format!("Bark {variant}"));
    }

    fn part(&mut self, attrs: &Value, faces: &[u16], material: usize, name: String) {
        let indices: Vec<u8> = faces.iter().flat_map(|i| i.to_le_bytes()).collect();
        let id = view(
            &mut self.doc,
            &mut self.bin,
            &indices,
            json!({"target":34963}),
        );
        let index = push(
            &mut self.doc,
            "accessors",
            json!({"bufferView":id,"componentType":5123,"count":faces.len(),"type":"SCALAR"}),
        );
        push(
            &mut self.doc,
            "meshes",
            json!({
                "name": name,
                "primitives": [{"attributes": attrs, "indices": index, "material": material}]
            }),
        );
    }

    fn node(&mut self, (x, z, shape): BatchId, trees: Instances, forms: usize) {
        let mut attrs = json!({
            "TRANSLATION": self.vectors(&trees.translations, false),
            "ROTATION": self.vectors(&trees.rotations, false),
            "SCALE": self.vectors(&trees.scales, false)
        });
        // Reuse transforms without tinting the bark with the foliage colour.
        let near = 2 * (shape + forms);
        self.instances(&attrs, 2 * shape + 1, format!("Bark-{x}-{z}-{shape}"));
        attrs["_COLOR_0"] = json!(self.vectors(&trees.colors, false));
        self.instances(&attrs, 2 * shape, format!("Canopy-{x}-{z}-{shape}"));
        self.instances(&attrs, near, format!("Leaves-{x}-{z}-{shape}"));
        attrs.as_object_mut().unwrap().remove("_COLOR_0");
        self.instances(&attrs, near + 1, format!("Branches-{x}-{z}-{shape}"));
    }

    fn instances(&mut self, attrs: &Value, mesh: usize, name: String) {
        push(
            &mut self.doc,
            "nodes",
            json!({
                "name": name, "mesh": mesh,
                "extensions": {"EXT_mesh_gpu_instancing": {"attributes": attrs}}
            }),
        );
    }

    fn bytes(mut self, evergreen: bool) -> Result<Vec<u8>> {
        let leaf = leaf_cover()?;
        let foliage = sprig()?;
        let [normal, roughness] = detail_maps(BARK)?;
        let mut textures = vec![
            ("image/png", leaf.as_slice()),
            ("image/jpeg", BARK),
            ("image/png", &normal),
            ("image/png", &roughness),
            ("image/png", &foliage),
        ];
        let conifers;
        if evergreen {
            conifers = [needles(false)?, needles(true)?];
            textures.extend(conifers.iter().map(|png| ("image/png", png.as_slice())));
        }
        for (mime, data) in textures {
            let pic = view(&mut self.doc, &mut self.bin, data, json!({}));
            let image = push(
                &mut self.doc,
                "images",
                json!({"mimeType":mime,"bufferView":pic}),
            );
            push(
                &mut self.doc,
                "textures",
                json!({"source":image,"sampler":0}),
            );
        }
        encode(&mut self.doc, &self.bin)
    }
}

/// Bake `[east, north, NAVD88 elevation, crown radius, height]` measurements in metres.
pub fn export(records: &[[f32; 5]], output_path: &Path) -> Result<()> {
    forest(records, &[], &[], output_path)
}

pub(super) fn forest(
    aspen: &[[f32; 5]],
    pines: &[[f32; 5]],
    spruce: &[[f32; 5]],
    output_path: &Path,
) -> Result<()> {
    let mut groups = batches(aspen)?;
    let mut forms = FORMS;
    for (index, rows) in [pines, spruce].into_iter().enumerate() {
        for ((x, z, form), batch) in batches(rows)? {
            groups.insert((x, z, form + FORMS * (index + 1)), batch);
            forms = FORMS * (index + 2);
        }
    }
    if groups.is_empty() {
        let mut doc = json!({"asset":{"version":"2.0"}, "scene":0, "scenes":[{}]});
        return Ok(fs::write(output_path, encode(&mut doc, &[])?)?);
    }
    fs::write(
        output_path,
        forest_bytes(groups, &(0..forms).collect::<Vec<_>>())?,
    )?;
    Ok(())
}

/// Shared unit crowns for streaming. A page only supplies transforms and tint.
pub(super) fn templates() -> Result<Vec<u8>> {
    let variants = [0, 1, FORMS, 2 * FORMS];
    let groups = (0..variants.len())
        .map(|shape| {
            let unit = Instances {
                translations: vec![[0.; 3]],
                rotations: vec![[0., 0., 0., 1.]],
                scales: vec![[1.; 3]],
                colors: vec![[1.; 3]],
            };
            ((0, 0, shape), unit)
        })
        .collect();
    forest_bytes(groups, &variants)
}

fn forest_bytes(groups: BTreeMap<BatchId, Instances>, variants: &[usize]) -> Result<Vec<u8>> {
    let evergreen = variants.iter().any(|&v| v >= FORMS);
    let mut doc = json!({
      "asset":{"version":"2.0"},
      "extensionsUsed":["EXT_mesh_gpu_instancing"],"extensionsRequired":["EXT_mesh_gpu_instancing"],
      "scene":0,"scenes":[{"nodes":(0..4*groups.len()).collect::<Vec<_>>()}],
      "materials":[{"name":"Deciduous canopy","alphaMode":"MASK","alphaCutoff":0.42,
         "pbrMetallicRoughness":{"baseColorTexture":{"index":0},"metallicFactor":0.,"roughnessFactor":0.94},
         "extras":{"castsShadow":true,"receivesShadow":true,"treeMotion":2,"treeDetail":"far"}},
         {"name":"Bark","alphaMode":"OPAQUE","normalTexture":{"index":2},
         "pbrMetallicRoughness":{"baseColorTexture":{"index":1},"metallicFactor":0.,"metallicRoughnessTexture":{"index":3}},
         "extras":{"castsShadow":true,"receivesShadow":true,"treeMotion":1,"treeDetail":"far"}}],
      "samplers":[{"minFilter":9987,"magFilter":9729,"wrapS":10497,"wrapT":10497}]
    });
    let mut leaves = doc["materials"][0].clone();
    leaves["name"] = json!("Leaf sprays");
    leaves["doubleSided"] = json!(true);
    leaves["extras"]["treeDetail"] = json!("near");
    leaves["pbrMetallicRoughness"]["baseColorTexture"]["index"] = json!(4);
    let mut wood = doc["materials"][1].clone();
    wood["name"] = json!("Trunk and branches");
    wood["extras"]["treeDetail"] = json!("near");
    push(&mut doc, "materials", leaves);
    push(&mut doc, "materials", wood);
    if evergreen {
        for index in [0, 2] {
            let mut needles = doc["materials"][index].clone();
            needles["name"] = json!(if index == 0 {
                "Conifer canopy"
            } else {
                "Needle sprays"
            });
            needles["extras"]["evergreen"] = json!(true);
            needles["pbrMetallicRoughness"]["baseColorTexture"]["index"] = json!(5 + index / 2);
            push(&mut doc, "materials", needles);
        }
    }
    let mut forest = Forest {
        doc,
        bin: Vec::new(),
    };
    for detailed in [false, true] {
        for &variant in variants {
            forest.mesh(variant, detailed);
        }
    }
    for (id, instance) in groups {
        forest.node(id, instance, variants.len());
    }
    forest.bytes(evergreen)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn connected_lean_and_wrapped_tangents() {
        let tree = Tree::shape(0, false);
        let stride = usize::from(TRUNK_SIDES) + 1;
        for row in 0..5 {
            let i = row * stride;
            let j = i + stride - 1;
            assert_eq!(tree.pos[i], tree.pos[j]);
            assert_eq!(tree.uv[j][0] - tree.uv[i][0], 1.);
            assert_eq!(tree.tangent[i], tree.tangent[j]);
        }
        assert!(tree.pos[..stride].iter().all(|p| p[1] < -0.04));
        // Above and below the bend use the same ring of indices.
        let span = usize::from(TRUNK_SIDES) * 6;
        for idx in 3 * stride..4 * stride {
            assert!(tree.wood[2 * span..3 * span].contains(&(idx as u16)));
            assert!(tree.wood[3 * span..4 * span].contains(&(idx as u16)));
        }
        for &[a, b, c] in tree.wood.as_chunks::<3>().0 {
            let [p, q, r] = [a, b, c].map(|i| Vec3::from(tree.pos[i as usize]));
            let n = Vec3::from(tree.normal[a as usize]);
            let t = Vec3::from_slice(&tree.tangent[a as usize]);
            assert!(n.dot(t).abs() < 1e-5);
            assert!((q - p).cross(r - p).dot(n) > 0.);
        }
    }

    #[test]
    fn bark_wraps_gradients_and_has_drier_dark_fissures() {
        let mut sample = GrayImage::new(4, 4);
        sample.put_pixel(0, 0, image::Luma([255]));
        assert!(relief(&sample, 3, 0).0[0] < 128);
        assert!(relief(&sample, 0, 3).0[1] < 128);
        assert!(relief(&sample, 1, 0).0[0] > 128);
        assert!(relief(&sample, 0, 1).0[1] > 128);
        assert!(relief(&sample, 0, 0).1[1] < relief(&sample, 1, 1).1[1]);
    }

    #[test]
    fn exported_trunks_share_foliage_poses_without_alpha_or_tint() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = dir.path().join("tree.glb");
        export(&[[12., 24., 180., 2.5, 9.]], &path)?;
        let data = fs::read(path)?;
        let len = u32::from_le_bytes(data[12..16].try_into()?) as usize;
        let doc: Value = serde_json::from_slice(&data[20..20 + len])?;
        let attrs =
            |i: usize| &doc["nodes"][i]["extensions"]["EXT_mesh_gpu_instancing"]["attributes"];
        assert_eq!(attrs(0)["TRANSLATION"], attrs(1)["TRANSLATION"]);
        assert!(attrs(0)["_COLOR_0"].is_null());
        assert!(attrs(1)["_COLOR_0"].is_number());
        assert_eq!(doc["materials"][0]["alphaMode"], "MASK");
        assert_eq!(doc["materials"][1]["alphaMode"], "OPAQUE");
        assert_eq!(doc["materials"][0]["extras"]["treeMotion"], 2);
        assert_eq!(doc["materials"][1]["extras"]["treeMotion"], 1);
        assert_eq!(doc["materials"][1]["normalTexture"]["index"], 2);
        assert_eq!(
            doc["materials"][1]["pbrMetallicRoughness"]["metallicRoughnessTexture"]["index"],
            3
        );
        assert_eq!(doc["images"][1]["mimeType"], "image/jpeg");
        assert_eq!(doc["images"].as_array().unwrap().len(), 5);
        assert_eq!(attrs(0)["TRANSLATION"], attrs(3)["TRANSLATION"]);
        assert_eq!(attrs(1), attrs(2));
        assert_eq!(doc["materials"][0]["extras"]["treeDetail"], "far");
        assert_eq!(doc["materials"][2]["extras"]["treeDetail"], "near");
        assert_eq!(doc["materials"][2]["doubleSided"], true);
        Ok(())
    }

    #[test]
    fn evergreen_levels_use_distinct_needles_and_share_the_placement() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = dir.path().join("forest.glb");
        forest(&[], &[[0., 0., 2900., 2., 15.]], &[], &path)?;
        let (doc, _) = super::super::glb::decode(&fs::read(path)?)?;
        let material = |i: usize| {
            let id = doc["nodes"][i]["mesh"].as_u64().unwrap() as usize;
            let index = doc["meshes"][id]["primitives"][0]["material"]
                .as_u64()
                .unwrap() as usize;
            &doc["materials"][index]
        };
        let attrs =
            |i: usize| &doc["nodes"][i]["extensions"]["EXT_mesh_gpu_instancing"]["attributes"];
        assert_eq!(attrs(1), attrs(2));
        for (i, level) in [(1, "far"), (2, "near")] {
            let mat = material(i);
            assert_eq!(mat["extras"]["evergreen"], true);
            assert_eq!(mat["extras"]["treeDetail"], level);
            assert_eq!(
                mat["pbrMetallicRoughness"]["baseColorTexture"]["index"],
                4 + i
            );
        }
        assert_eq!(doc["images"].as_array().unwrap().len(), 7);
        Ok(())
    }

    #[test]
    fn authored_bounds_preserve_measured_dimensions() {
        for (variant, detailed) in (0..FORMS).flat_map(|i| [(i, false), (i, true)]) {
            let tree = Tree::shape(variant, detailed);
            let radius = tree
                .pos
                .iter()
                .map(|[x, _, z]| x.hypot(*z))
                .fold(0., f32::max);
            let height = tree.pos.iter().map(|p| p[1]).fold(0., f32::max);
            assert!((radius - 1.).abs() < 1e-6 && (height - 1.).abs() < 1e-6);
            assert!(tree.index.iter().all(|&i| usize::from(i) < tree.pos.len()));
        }
    }

    #[test]
    fn trees_use_site_coordinates_and_absolute_elevation() -> Result<()> {
        let groups = batches(&[[21., -54., 219., 3., 12.]])?;
        let tree = groups.values().next().unwrap();
        assert_eq!(tree.translations, [[21., 219., 54.]]);
        assert_eq!(tree.scales, [[3., 12., 3.]]);
        assert!(batches(&[[0., 0., 1., f32::NAN, 3.]]).is_err());
        Ok(())
    }
}
