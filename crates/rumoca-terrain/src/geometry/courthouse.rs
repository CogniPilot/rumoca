//! Fit the Modelica civic orders to the surveyed parcel, then tessellate them in ENU.
#[cfg(terrain_survey)]
use super::Layer;
use super::{Building, Mesh, Point};
use crate::rules::{
    court_dial, court_dome, court_finish, court_layout, court_member, court_orders,
};
#[cfg(terrain_survey)]
use crate::rules::{court_fit, court_survey};
#[cfg(terrain_survey)]
use geo::Area;
use geo::MinimumRotatedRect;
use glam::DVec2;
use std::f64::consts::{PI, TAU};

struct Frame {
    center: DVec2,
    axis: DVec2,
    width: f64,
    depth: f64,
}

impl Frame {
    fn new(b: &Building) -> Option<Self> {
        let rect = b.polygon().minimum_rotated_rect()?;
        let corners = rect.exterior().0.as_slice();
        let at = |i: usize| DVec2::new(corners[i].x, corners[i].y);
        let along = at(1) - at(0);
        Some(Self {
            center: (at(2) + at(0)) * 0.5,
            axis: along.try_normalize()?,
            width: along.length(),
            depth: at(2).distance(at(1)),
        })
    }
}

/// Crown samples belong to concentric bands, not to another full storey.
/// A tall parapet or off-centre penthouse cannot trigger a civic clock tower.
#[cfg(terrain_survey)]
pub(crate) fn fit(b: &mut Building, usage: Option<&str>, samples: &[(DVec2, f64)]) -> bool {
    let Some(frame) = Frame::new(b) else {
        return false;
    };
    let mut bands: [Vec<f64>; 5] = Default::default();
    for &(p, z) in samples {
        let [band] =
            court_survey::evaluate([p.distance(frame.center), frame.width.min(frame.depth)]);
        if z.is_finite() && band > 0. {
            bands[band as usize].push(z);
        }
    }
    let support = bands[1..].iter().map(Vec::len).min().unwrap_or(0);
    if support == 0 {
        return false;
    }
    for band in &mut bands[1..] {
        band.sort_unstable_by(f64::total_cmp);
    }
    let middle = |i: usize| bands[i][bands[i].len() / 2];
    let civic = matches!(usage, Some("civic" | "government" | "courthouse"));
    let [accepted, height, rise] = court_fit::evaluate([
        f64::from(civic),
        frame.width,
        frame.depth,
        b.polygon().unsigned_area(),
        b.holes.len() as f64,
        bands[1][bands[1].len() - 1],
        middle(2),
        middle(3),
        middle(4),
        support as f64,
    ]);
    if accepted < 1. {
        return false;
    }
    b.layer = Layer::Courthouse;
    b.height = height as f32;
    b.rise = rise as f32;
    true
}

// Each order is a row of the compiled Modelica parameter matrix.
fn orders() -> &'static [[f64; 14]] {
    let [count] = court_orders::evaluate([]);
    let start = court_orders::model::p_slot("parts").expect("Courthouse.Orders.parts");
    court_orders::model::DEFAULT_P[start..start + 14 * count as usize]
        .as_chunks()
        .0
}

#[derive(Clone, Copy)]
struct Basis {
    position: DVec2,
    axis: DVec2,
    base: f64,
}
impl Basis {
    fn xy(self, x: f64, y: f64) -> DVec2 {
        self.position + self.axis * x - self.axis.perp() * y
    }
    fn p(self, x: f64, y: f64, z: f64) -> Point {
        let p = self.xy(x, y);
        [p.x as f32, p.y as f32, (self.base + z) as f32]
    }
}

#[derive(Clone, Copy)]
struct Finish {
    color: Point,
    glass: bool,
}
impl Finish {
    fn new(kind: f64) -> Self {
        let [r, g, b, glass] = court_finish::evaluate([kind]);
        Self {
            color: [r, g, b].map(|v| v as f32),
            glass: glass > 0.,
        }
    }
    fn tri(self, mesh: &mut Mesh, triangle: [Point; 3]) {
        mesh.tri(self.color, triangle)
    }
    fn quad(self, mesh: &mut Mesh, [a, b, c, d]: [Point; 4]) {
        self.tri(mesh, [a, b, c]);
        self.tri(mesh, [a, c, d]);
    }

    // Virtual rooms require two triangles sharing one rectangular UV frame.
    // Arched transoms and reveals retain the finish without another room.
    fn front(self, mesh: &mut Mesh, [a, b, c, d]: [Point; 4]) {
        if self.glass {
            mesh.glass(self.color, [a, b, c]);
            mesh.glass(self.color, [a, c, d]);
        } else {
            self.quad(mesh, [a, b, c, d]);
        }
    }
}

struct Piece {
    basis: Basis,
    finish: Finish,
    rx: f64,
    ry: f64,
    h: f64,
    taper: f64,
    steps: usize,
    ribs: usize,
}

impl Piece {
    fn draw(&self, mesh: &mut Mesh, shape: usize) {
        match shape {
            0 => self.frustum(mesh, 4),
            1 => self.frustum(mesh, 8),
            2 => self.frustum(mesh, self.steps * 2),
            3 => self.arch(mesh),
            4 => self.dial(mesh),
            5 => self.pediment(mesh),
            6 => self.dome(mesh),
            _ => unreachable!("Unknown Courthouse.Orders section"),
        }
    }

    fn frustum(&self, mesh: &mut Mesh, n: usize) {
        let at = |i: usize, t: f64| {
            let theta = TAU * ((i % n) as f64 + 0.5) / n as f64;
            let scale =
                (1. + (self.taper - 1.) * t) * if n == 4 { std::f64::consts::SQRT_2 } else { 1. };
            self.basis.p(
                self.rx * scale * theta.cos(),
                -self.ry * scale * theta.sin(),
                self.h * t,
            )
        };
        for i in 0..n {
            let face = [at(i, 0.), at(i + 1, 0.), at(i + 1, 1.), at(i, 1.)];
            if n == 4 && i == 2 {
                self.finish.front(mesh, face);
            } else {
                self.finish.quad(mesh, face);
            }
            if i > 0 && i + 1 < n {
                self.finish.tri(mesh, [at(0, 1.), at(i, 1.), at(i + 1, 1.)]);
                self.finish.tri(mesh, [at(0, 0.), at(i + 1, 0.), at(i, 0.)]);
            }
        }
    }

    fn pediment(&self, mesh: &mut Mesh) {
        let section = |y| {
            [
                self.basis.p(-self.rx, y, 0.),
                self.basis.p(self.rx, y, 0.),
                self.basis.p(0., y, self.h),
            ]
        };
        let [a, b, c] = section(self.ry);
        let [d, e, f] = section(-self.ry);
        self.finish.tri(mesh, [a, b, c]);
        self.finish.tri(mesh, [d, f, e]);
        self.finish.quad(mesh, [b, e, f, c]);
        self.finish.quad(mesh, [c, f, d, a]);
    }

    fn arch(&self, mesh: &mut Mesh) {
        let spring = self.h - self.rx;
        let p = |x, y, z| self.basis.p(x, y, z);
        let at = |i: usize, y| {
            let a = PI * i as f64 / self.steps as f64;
            p(self.rx * a.cos(), y, spring + self.rx * a.sin())
        };
        let y = self.ry;
        self.finish.front(
            mesh,
            [
                p(-self.rx, y, 0.),
                p(self.rx, y, 0.),
                at(0, y),
                at(self.steps, y),
            ],
        );
        for i in 0..self.steps {
            self.finish
                .tri(mesh, [p(0., y, spring), at(i, y), at(i + 1, y)]);
            self.finish
                .quad(mesh, [at(i, y), at(i, -y), at(i + 1, -y), at(i + 1, y)]);
        }
    }

    fn dome(&self, mesh: &mut Mesh) {
        let around = 4 * self.ribs;
        let at = |i: usize, j: usize| {
            let [x, y, z] = court_dome::evaluate([
                i as f64,
                (j % around) as f64,
                self.steps as f64,
                self.ribs as f64,
                self.taper,
            ]);
            self.basis.p(self.rx * x, -self.ry * y, self.h * z)
        };
        let mut ring: Vec<_> = (0..around).map(|j| at(0, j)).collect();
        for i in 1..=self.steps {
            let next: Vec<_> = (0..around).map(|j| at(i, j)).collect();
            for j in 0..around {
                let k = (j + 1) % around;
                self.finish.quad(mesh, [ring[j], ring[k], next[k], next[j]]);
            }
            ring = next;
        }
    }

    fn dial(&self, mesh: &mut Mesh) {
        let r = self.rx;
        let n = self.steps * 4;
        let at = |i: usize| {
            let theta = TAU * (i % n) as f64 / n as f64;
            self.basis.p(r * theta.cos(), self.ry, r * theta.sin())
        };
        for i in 0..n {
            self.finish
                .tri(mesh, [self.basis.p(0., self.ry, 0.), at(i), at(i + 1)]);
        }
        for i in 0..court_dial::evaluate([0.])[0] as usize {
            let [_, theta, start, end, w, ink] = court_dial::evaluate([i as f64]);
            let (s, c) = theta.sin_cos();
            let mark = |a: f64, b: f64| {
                self.basis
                    .p(r * (a * c + b * s), self.ry + 0.025, r * (b * c - a * s))
            };
            Finish::new(ink).quad(
                mesh,
                [mark(-w, start), mark(w, start), mark(w, end), mark(-w, end)],
            );
        }
    }
}

struct Assembly {
    terrace: f64,
    rise: f64,
    near: f64,
    steps: usize,
    ribs: usize,
}

impl Assembly {
    fn members(&self, mesh: &mut Mesh, basis: Basis, group: usize, width: f64, depth: f64) {
        for &[
            frame,
            detail,
            shape,
            kind,
            x,
            y,
            z,
            a,
            b,
            h,
            taper,
            n,
            dx,
            dz,
        ] in orders()
        {
            if frame as usize != group || detail > self.near {
                continue;
            }
            for i in 0..n as usize {
                let [x, y, z, rx, ry, h] = court_member::evaluate([
                    width,
                    depth,
                    self.terrace,
                    self.rise,
                    width,
                    frame,
                    x,
                    y,
                    z,
                    a,
                    b,
                    h,
                    i as f64,
                    dx,
                    dz,
                ]);
                let part = Piece {
                    basis: Basis {
                        position: basis.xy(x, y),
                        base: basis.base + z,
                        ..basis
                    },
                    finish: Finish::new(kind),
                    rx,
                    ry,
                    h,
                    taper,
                    steps: self.steps,
                    ribs: self.ribs,
                };
                part.draw(mesh, shape as usize);
            }
        }
    }

    fn facade(&self, mesh: &mut Mesh, a: DVec2, b: DVec2, base: f64) {
        let Some(axis) = (b - a).try_normalize() else {
            return;
        };
        let width = a.distance(b);
        let [eaves, bays, drop, _, _] = court_layout::evaluate([width, self.terrace, self.near]);
        let basis = Basis {
            position: (a + b) * 0.5,
            axis,
            base,
        };
        let p = |x, z| basis.p(x * width, 0., z);
        Finish::new(0.).quad(
            mesh,
            [p(-0.5, -drop), p(0.5, -drop), p(0.5, eaves), p(-0.5, eaves)],
        );
        self.members(mesh, basis, 2, width, width);
        for i in 0..bays as usize {
            let position = a.lerp(b, (i as f64 + 0.5) / bays);
            self.members(mesh, Basis { position, ..basis }, 3, width, width);
        }
    }
}

pub(super) fn draw(mesh: &mut Mesh, b: &Building, near: bool) {
    let Some(frame) = Frame::new(b) else {
        return;
    };
    let terrace = f64::from(b.height - b.rise);
    let [eaves, _, _, steps, ribs] = court_layout::evaluate([frame.width, terrace, near.into()]);
    let assembly = Assembly {
        terrace,
        rise: b.rise.into(),
        near: near.into(),
        steps: steps as usize,
        ribs: ribs as usize,
    };
    let base = f64::from(b.base);
    let mut basis = Basis {
        position: frame.center,
        axis: frame.axis,
        base,
    };
    assembly.members(mesh, basis, 0, frame.width, frame.depth);
    let (mut width, mut depth) = (frame.width, frame.depth);
    for _ in 0..4 {
        assembly.members(mesh, basis, 1, width, depth);
        basis.axis = basis.axis.perp();
        std::mem::swap(&mut width, &mut depth);
    }
    let xy = |i: usize| DVec2::from(b.outline[i % b.outline.len()].map(f64::from));
    for i in 0..b.outline.len() {
        assembly.facade(mesh, xy(i), xy(i + 1), base);
    }
    let coords = b
        .outline
        .iter()
        .flatten()
        .copied()
        .map(f64::from)
        .collect::<Vec<_>>();
    let ids = earcutr::earcut(&coords, &[], 2).expect("valid surveyed civic outline");
    for face in ids.as_chunks::<3>().0 {
        Finish::new(3.).tri(
            mesh,
            face.map(|i| [b.outline[i][0], b.outline[i][1], (base + eaves) as f32]),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::geometry::{Palette, Style, building};

    fn cross() -> Building {
        Building {
            outline: vec![
                [-26., -13.],
                [-13., -13.],
                [-13., -26.],
                [13., -26.],
                [13., -13.],
                [26., -13.],
                [26., 13.],
                [13., 13.],
                [13., 26.],
                [-13., 26.],
                [-13., 13.],
                [-26., 13.],
            ],
            holes: vec![],
            street: None,
            seed: 1,
            base: 168.,
            layer: Layer::Whole,
            height: 25.,
            rise: 0.,
            roof: [0.2; 3],
            colors: Palette::default(),
            style: Style::Masonry,
        }
    }

    fn readings() -> Vec<(DVec2, f64)> {
        [DVec2::X, DVec2::Y, DVec2::NEG_X, DVec2::NEG_Y]
            .into_iter()
            .flat_map(|axis| {
                [(1., 59.2), (2.6, 47.67), (5.5, 38.25), (10., 21.97)].map(|(r, z)| (axis * r, z))
            })
            .collect()
    }

    #[test]
    fn civic_tag_and_radial_dome_profile_are_both_required() {
        let mut building = cross();
        let data = readings();
        assert!(!fit(&mut building, Some("office"), &data));
        assert!(!fit(&mut building, Some("civic"), &[]));
        let flat: Vec<_> = data.iter().map(|&(p, _)| (p, 22.)).collect();
        assert!(!fit(&mut building, Some("civic"), &flat));
        assert_eq!(building.height, 25.);
        assert!(fit(&mut building, Some("civic"), &data));
        assert_eq!(building.height, 59.2);
        assert!((building.height - building.rise - 21.97).abs() < 0.001);
    }

    #[test]
    fn arched_glazing_has_one_quad_per_virtual_room() {
        let mut shell = cross();
        assert!(fit(&mut shell, Some("courthouse"), &readings()));
        for near in [false, true] {
            let mut mesh = Mesh::default();
            building(&mut mesh, &shell, near);
            let (doc, data) =
                crate::preview::glb::decode(&mesh.district_glb(near).unwrap()).unwrap();
            let glass = &doc["meshes"][0]["primitives"][1];
            let position = glass["attributes"]["POSITION"].as_u64().unwrap() as usize;
            let accessor = &doc["accessors"][position];
            let view = &doc["bufferViews"][accessor["bufferView"].as_u64().unwrap() as usize];
            let start = view["byteOffset"].as_u64().unwrap() as usize;
            let stride = view["byteStride"].as_u64().unwrap() as usize;
            let point = |i: usize| &data[start + i * stride..start + i * stride + 12];
            let count = accessor["count"].as_u64().unwrap() as usize;
            assert!(count > 0 && count.is_multiple_of(6));
            for i in (0..count).step_by(6) {
                assert_eq!(point(i), point(i + 3));
                assert_eq!(point(i + 2), point(i + 4));
                assert_eq!(&point(i)[4..8], &point(i + 1)[4..8]);
                assert_ne!(&point(i)[4..8], &point(i + 2)[4..8]);
            }
        }
    }

    #[test]
    fn both_lods_keep_the_measured_summit_and_glazed_fronts() {
        let mut shell = cross();
        assert!(fit(&mut shell, Some("courthouse"), &readings()));
        let sizes = [false, true].map(|near| {
            let mut mesh = Mesh::default();
            building(&mut mesh, &shell, near);
            let glb = mesh.glb();
            let end = 20 + u32::from_le_bytes(glb[12..16].try_into().unwrap()) as usize;
            let doc: serde_json::Value = serde_json::from_slice(&glb[20..end]).unwrap();
            let parts = doc["meshes"][0]["primitives"].as_array().unwrap();
            assert_eq!(parts.len(), 2);
            let id = parts[0]["attributes"]["POSITION"].as_u64().unwrap() as usize;
            let top = doc["accessors"][id]["max"][1].as_f64().unwrap();
            assert!((top - 227.2).abs() < 0.001);
            glb.len()
        });
        assert!(sizes[1] > sizes[0]);
    }
}
