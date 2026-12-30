//! Indexed scene primitives. Positions and normals are XYZ triples. UVs are
//! pairs and every three indices describe one outward-facing triangle.
use glam::{Vec2, Vec3};
use std::f32::consts::{PI, TAU};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
#[derive(Default)]
pub struct Primitive {
    positions: Vec<f32>,
    normals: Vec<f32>,
    uv: Vec<f32>,
    indices: Vec<u32>,
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Primitive {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn positions(&self) -> Vec<f32> {
        self.positions.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn normals(&self) -> Vec<f32> {
        self.normals.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn uv(&self) -> Vec<f32> {
        self.uv.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn indices(&self) -> Vec<u32> {
        self.indices.clone()
    }
}

#[derive(Clone, Copy)]
struct Grid {
    columns: u32,
    rows: u32,
}

impl Grid {
    fn flat(columns: Option<u32>, rows: Option<u32>) -> Self {
        Self {
            columns: count(columns, 1, 1),
            rows: count(rows, 1, 1),
        }
    }
}

fn count(value: Option<u32>, default: u32, minimum: u32) -> u32 {
    // Keep malformed segment counts from overflowing a WebAssembly allocation.
    value.unwrap_or(default).clamp(minimum, 1024)
}

impl Primitive {
    fn push(&mut self, p: Vec3, n: Vec3, uv: Vec2) {
        self.positions.extend(p.to_array());
        self.normals.extend(n.to_array());
        self.uv.extend(uv.to_array());
    }

    fn patch(&mut self, grid: Grid, poles: [bool; 2], sample: impl Fn(f32, f32) -> (Vec3, Vec3)) {
        let start = (self.positions.len() / 3) as u32;
        let Grid { columns, rows } = grid;
        for j in 0..=rows {
            let v = j as f32 / rows as f32;
            for i in 0..=columns {
                let u = i as f32 / columns as f32;
                let (p, n) = sample(u, v);
                self.push(p, n, Vec2::new(u, 1. - v));
            }
        }
        for j in 0..rows {
            let first = start + j * (columns + 1);
            for a in first..first + columns {
                let b = a + columns + 1;
                if j > 0 || !poles[0] {
                    self.indices.extend([a, b, a + 1]);
                }
                if j + 1 < rows || !poles[1] {
                    self.indices.extend([b, b + 1, a + 1]);
                }
            }
        }
    }

    fn face(&mut self, grid: Grid, normal: Vec3, right: Vec3, up: Vec3, size: Vec3) {
        self.patch(grid, [false, false], |u, v| {
            let p = normal * 0.5 + right * (u - 0.5) + up * (0.5 - v);
            (p * size, normal)
        });
    }

    fn cap(&mut self, shape: &Cylinder, radius: f32, side: f32) {
        if radius <= 0. {
            return;
        }
        let center = (self.positions.len() / 3) as u32;
        let origin = Vec3::Y * (side * shape.height * 0.5);
        let normal = Vec3::Y * side;
        self.push(origin, normal, Vec2::splat(0.5));
        for i in 0..=shape.grid.columns {
            let (s, c) = shape
                .arc
                .angle(i as f32 / shape.grid.columns as f32)
                .sin_cos();
            let uv = Vec2::new(c, s * side) * 0.5 + Vec2::splat(0.5);
            self.push(origin + Vec3::new(s, 0., c) * radius, normal, uv);
        }
        for i in 0..shape.grid.columns {
            let a = center + 1 + i;
            let b = a + 1;
            self.indices.extend(if side > 0. {
                [center, a, b]
            } else {
                [center, b, a]
            });
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub fn plane(
    width: Option<f32>,
    height: Option<f32>,
    columns: Option<u32>,
    rows: Option<u32>,
) -> Primitive {
    let mut mesh = Primitive::default();
    let size = Vec3::new(width.unwrap_or(1.), height.unwrap_or(1.), 0.);
    mesh.face(Grid::flat(columns, rows), Vec3::Z, Vec3::X, Vec3::Y, size);
    mesh
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub fn cuboid(
    width: Option<f32>,
    height: Option<f32>,
    depth: Option<f32>,
    x: Option<u32>,
    y: Option<u32>,
    z: Option<u32>,
) -> Primitive {
    let mut mesh = Primitive::default();
    let size = Vec3::new(
        width.unwrap_or(1.),
        height.unwrap_or(1.),
        depth.unwrap_or(1.),
    );
    for (normal, right, up, grid) in [
        (Vec3::X, -Vec3::Z, Vec3::Y, Grid::flat(z, y)),
        (Vec3::Y, Vec3::X, -Vec3::Z, Grid::flat(x, z)),
        (Vec3::Z, Vec3::X, Vec3::Y, Grid::flat(x, y)),
    ] {
        mesh.face(grid, normal, right, up, size);
        if normal == Vec3::Y {
            mesh.face(grid, -normal, right, -up, size);
        } else {
            mesh.face(grid, -normal, -right, up, size);
        }
    }
    mesh
}

struct Arc {
    start: f32,
    length: f32,
}

impl Arc {
    fn angle(&self, t: f32) -> f32 {
        self.start + self.length * t
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub fn sphere(
    radius: Option<f32>,
    columns: Option<u32>,
    rows: Option<u32>,
    phi_start: Option<f32>,
    phi_length: Option<f32>,
    theta_start: Option<f32>,
    theta_length: Option<f32>,
) -> Primitive {
    let mut mesh = Primitive::default();
    let radius = radius.unwrap_or(1.);
    let grid = Grid {
        columns: count(columns, 32, 3),
        rows: count(rows, 16, 2),
    };
    let phi = Arc {
        start: phi_start.unwrap_or(0.),
        length: phi_length.unwrap_or(TAU),
    };
    let start = theta_start.unwrap_or(0.).clamp(0., PI);
    let theta = Arc {
        start,
        length: theta_length.unwrap_or(PI).clamp(0., PI - start),
    };
    let poles = [start == 0., theta.angle(1.) == PI];
    mesh.patch(grid, poles, |u, v| {
        let (s, c) = phi.angle(u).sin_cos();
        let (r, y) = theta.angle(v).sin_cos();
        let n = Vec3::new(-c * r, y, s * r);
        (radius * n, n)
    });
    mesh
}

struct Cylinder {
    top: f32,
    bottom: f32,
    height: f32,
    grid: Grid,
    arc: Arc,
}

impl Cylinder {
    fn mesh(&self, open: bool) -> Primitive {
        let mut mesh = Primitive::default();
        let slope = if self.height == 0. {
            0.
        } else {
            (self.bottom - self.top) / self.height
        };
        mesh.patch(self.grid, [self.top == 0., self.bottom == 0.], |u, v| {
            let (s, c) = self.arc.angle(u).sin_cos();
            let radius = self.top + (self.bottom - self.top) * v;
            let p = Vec3::new(radius * s, self.height * (0.5 - v), radius * c);
            (p, Vec3::new(s, slope, c).normalize())
        });
        if !open {
            mesh.cap(self, self.top, 1.);
            mesh.cap(self, self.bottom, -1.);
        }
        mesh
    }
}

/// The optional final pair contains the starting angle and angular span in radians.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub fn cylinder(
    top: Option<f32>,
    bottom: Option<f32>,
    height: Option<f32>,
    columns: Option<u32>,
    rows: Option<u32>,
    open: Option<bool>,
    angles: Option<Vec<f32>>,
) -> Primitive {
    let arc = angles.as_deref().unwrap_or_default();
    Cylinder {
        top: top.unwrap_or(1.),
        bottom: bottom.unwrap_or(1.),
        height: height.unwrap_or(1.),
        grid: Grid {
            columns: count(columns, 32, 3),
            rows: count(rows, 1, 1),
        },
        arc: Arc {
            start: arc.first().copied().unwrap_or(0.),
            length: arc.get(1).copied().unwrap_or(TAU),
        },
    }
    .mesh(open.unwrap_or(false))
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub fn cone(
    radius: Option<f32>,
    height: Option<f32>,
    columns: Option<u32>,
    rows: Option<u32>,
    open: Option<bool>,
    start: Option<f32>,
    length: Option<f32>,
) -> Primitive {
    let angles = vec![start.unwrap_or(0.), length.unwrap_or(TAU)];
    cylinder(Some(0.), radius, height, columns, rows, open, Some(angles))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn verify(mesh: Primitive, triangles: usize) {
        assert_eq!(mesh.indices.len(), triangles * 3);
        assert_eq!(mesh.positions.len(), mesh.normals.len());
        assert_eq!(mesh.uv.len() * 3, mesh.positions.len() * 2);
        assert!(mesh.uv.iter().all(|v| (0.0..=1.0).contains(v)));
        for triangle in mesh.indices.chunks_exact(3) {
            let pos = |i: u32| Vec3::from_slice(&mesh.positions[3 * i as usize..]);
            let normal = |i: u32| Vec3::from_slice(&mesh.normals[3 * i as usize..]);
            let [a, b, c] = [triangle[0], triangle[1], triangle[2]];
            let facing = (pos(b) - pos(a)).cross(pos(c) - pos(a));
            assert!(facing.dot(normal(a) + normal(b) + normal(c)) > 0.);
            assert!(normal(a).is_normalized());
        }
    }

    #[test]
    fn indexed_geometry_has_outward_winding_and_unit_normals() {
        verify(plane(None, None, Some(3), Some(2)), 12);
        verify(cuboid(None, Some(3.), None, None, None, None), 12);
        verify(sphere(None, Some(8), Some(4), None, None, None, None), 48);
        verify(
            cylinder(Some(0.5), None, None, Some(8), None, None, None),
            32,
        );
        verify(cone(None, None, Some(8), None, None, None, None), 16);
    }

    #[test]
    fn partial_open_cylinder_preserves_endpoints_and_omits_caps() {
        let shell = cylinder(
            None,
            None,
            Some(2.),
            Some(8),
            Some(2),
            Some(true),
            Some(vec![0., PI]),
        );
        assert_eq!(Vec3::from_slice(&shell.positions), Vec3::new(0., 1., 1.));
        assert!(Vec3::from_slice(&shell.positions[24..]).abs_diff_eq(Vec3::new(0., 1., -1.), 1e-5));
        verify(shell, 32);
    }

    #[test]
    fn water_patch_covers_the_complete_plane() {
        let grid = plane(Some(6000.), Some(6000.), Some(192), Some(192));
        assert_eq!(grid.positions.len(), 193 * 193 * 3);
        assert_eq!(grid.indices.len(), 192 * 192 * 6);
        assert_eq!(&grid.positions[..3], &[-3000., 3000., 0.]);
        assert_eq!(
            &grid.positions[grid.positions.len() - 3..],
            &[3000., -3000., 0.]
        );
    }
}
