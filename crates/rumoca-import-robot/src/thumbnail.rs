// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Offline pack thumbnails. Render the preview geometry at its initial pose,
//! including the extra pivot frame of each non-origin hinge.
use crate::{assembly::Pose, scene_mesh::Surface};
use anyhow::{Result, ensure};
use glam::{Mat3, Vec2, Vec3};
use image_webp::{ColorType, WebPEncoder};
use std::sync::Arc;

const WIDTH: usize = 720;
const HEIGHT: usize = 480;
const SS: usize = 2;
const W: usize = WIDTH * SS;
const H: usize = HEIGHT * SS;

pub(crate) struct Instance {
    pub world: Pose,
    pub surfaces: Arc<[Surface]>,
    pub tint: Option<[f64; 4]>,
}
impl Instance {
    pub(crate) fn color(&self, s: &Surface) -> [f64; 4] {
        self.tint.or(s.color).unwrap_or([0.55, 0.59, 0.62, 1.])
    }
}

struct Camera {
    frame: Mat3,
    center: Vec3,
    scale: f32,
}

pub(crate) struct Preview {
    pub bytes: Vec<u8>,
    pub height: f64,
    pub radius: f64,
}

fn bounds(objects: &[Instance], frame: Mat3) -> (Vec3, Vec3) {
    let mut lo = Vec3::splat(f32::INFINITY);
    let mut hi = -lo;
    for item in objects {
        let r = frame * Mat3::from_quat(item.world.rotation.as_quat());
        let t = frame * item.world.position.as_vec3();
        for s in item.surfaces.iter().filter(|s| item.color(s)[3] > 0.) {
            for p in &s.mesh.positions {
                let v = t + r * Vec3::from_array(*p);
                lo = lo.min(v);
                hi = hi.max(v);
            }
        }
    }
    (lo, hi)
}

impl Camera {
    fn fit(objects: &[Instance]) -> Result<Self> {
        let direction = Vec3::new(1., -0.56, 0.22).normalize();
        let right = Vec3::Z.cross(direction).normalize();
        let down = right.cross(direction);
        let frame = Mat3::from_cols(right, down, direction).transpose();
        let (lo, hi) = bounds(objects, frame);
        let size = hi - lo;
        let scale = 0.89 * ((W as f32) / size.x).min((H as f32) / size.y);
        ensure!(
            scale > 0. && scale.is_finite(),
            "no visible geometry to frame"
        );
        Ok(Self {
            frame,
            center: (hi + lo) * 0.5,
            scale,
        })
    }

    fn draw(&self, canvas: &mut Canvas, item: &Instance) {
        let r = self.frame * Mat3::from_quat(item.world.rotation.as_quat());
        let at = (self.frame * item.world.position.as_vec3() - self.center) * self.scale
            + Vec3::new(W as f32 * 0.5, H as f32 * 0.5, 0.);
        for surface in item.surfaces.iter() {
            let [red, green, blue, alpha] = item.color(surface).map(|c| c as f32);
            if alpha <= 0. {
                continue;
            }
            let color = Vec3::new(red, green, blue);
            let mesh = &surface.mesh;
            let vertices = mesh
                .positions
                .iter()
                .zip(&mesh.normals)
                .map(|(&p, &n)| Vertex {
                    p: at + (r * Vec3::from(p)) * self.scale,
                    n: r * Vec3::from(n),
                })
                .collect::<Vec<_>>();
            for face in mesh.indices.as_chunks::<3>().0 {
                canvas.triangle(face.map(|i| vertices[i as usize]), color, alpha);
            }
        }
    }
}

#[derive(Clone, Copy)]
struct Vertex {
    p: Vec3,
    n: Vec3,
}

struct Canvas {
    depth: Vec<f32>,
    pixels: Vec<[u8; 4]>,
}

fn shade(n: Vec3, rgb: Vec3, alpha: f32) -> [u8; 4] {
    let key = Vec3::new(-0.48, -0.71, 0.52);
    let rim = Vec3::new(0.82, -0.40, -0.40);
    let value = rgb * (0.30 - 0.09 * n.y + 0.65 * n.dot(key).max(0.))
        + Vec3::splat(
            0.23 * n.dot(rim).max(0.).powi(3)
                + 0.17 * n.dot((key + Vec3::Z).normalize()).max(0.).powi(22),
        );
    let [r, g, b] = value
        .to_array()
        .map(|x| (255. * x.clamp(0., 1.).sqrt()).round() as u8);
    [r, g, b, (255. * alpha).round() as u8]
}

impl Canvas {
    fn triangle(&mut self, [a, b, c]: [Vertex; 3], color: Vec3, alpha: f32) {
        let p = a.p.truncate();
        let u = b.p.truncate() - p;
        let v = c.p.truncate() - p;
        let det = u.perp_dot(v);
        if det.abs() < 1e-7 {
            return;
        }
        let lo = a.p.min(b.p).min(c.p);
        let hi = a.p.max(b.p).max(c.p);
        let xs = lo.x as usize..(hi.x.ceil() as usize).min(W);
        let ys = lo.y as usize..(hi.y.ceil() as usize).min(H);
        for (x, y) in ys.flat_map(|y| xs.clone().map(move |x| (x, y))) {
            let d = Vec2::new(x as f32 + 0.5, y as f32 + 0.5) - p;
            let w1 = d.perp_dot(v) / det;
            let w2 = u.perp_dot(d) / det;
            let w0 = 1. - w1 - w2;
            if w0.min(w1).min(w2) < -0.00001 {
                continue;
            }
            let depth = w0 * a.p.z + w1 * b.p.z + w2 * c.p.z;
            let i = y * W + x;
            if depth <= self.depth[i] + 0.0005 {
                continue;
            }
            self.depth[i] = depth;
            let n = (w0 * a.n + w1 * b.n + w2 * c.n).normalize_or_zero();
            self.pixels[i] = shade(n, color, alpha);
        }
    }

    fn sample(&self, x: usize, y: usize) -> [u8; 4] {
        let mut total = 0u32;
        let mut rgb = [0u32; 3];
        for k in 0..SS * SS {
            let (j, i) = (k / SS, k % SS);
            let p = self.pixels[(y * SS + j) * W + x * SS + i].map(u32::from);
            for c in 0..3 {
                rgb[c] += p[c] * p[3];
            }
            total += p[3];
        }
        let [r, g, b] = rgb.map(|c| (c / total.max(1)) as u8);
        [r, g, b, (total / (SS * SS) as u32) as u8]
    }
}

pub(crate) fn render(objects: &[Instance]) -> Result<Preview> {
    let camera = Camera::fit(objects)?;
    let mut canvas = Canvas {
        depth: vec![f32::NEG_INFINITY; W * H],
        pixels: vec![[0; 4]; W * H],
    };
    for instance in objects {
        camera.draw(&mut canvas, instance);
    }
    let pixels = (0..WIDTH * HEIGHT)
        .flat_map(|i| canvas.sample(i % WIDTH, i / WIDTH))
        .collect::<Vec<_>>();
    let mut bytes = Vec::new();
    WebPEncoder::new(&mut bytes).encode(&pixels, WIDTH as u32, HEIGHT as u32, ColorType::Rgba8)?;
    let (lo, hi) = bounds(objects, Mat3::IDENTITY);
    Ok(Preview {
        bytes,
        height: f64::from((lo.z + hi.z) * 0.5),
        radius: f64::from((hi - lo).length() * 0.5),
    })
}
