//! Drape green runs in a local worker. Fully green squares need only two
//! triangles, but no square can cross an elevation-cell boundary.
use super::{Mesh, Point, encode};
use crate::{geodata::Raster, rules::ground_lawn};
use anyhow::{Result, ensure};
use glam::{vec2, vec3};
use serde::Deserialize;
use serde_json::json;

#[derive(Deserialize)]
pub(crate) struct Lawn {
    grid: Raster,
    side: usize,
    lawn: Vec<[usize; 3]>,
}

struct Drape {
    grid: Raster,
    side: usize,
    step: f64,
    mask: Vec<u8>,
    posts: Vec<u32>,
    mesh: Mesh,
}

impl Lawn {
    fn drape(self) -> Result<Mesh> {
        let Self { grid, side, lawn } = self;
        grid.check()?;
        let cells = grid.side - 1;
        ensure!(
            side.is_power_of_two() && side <= 256 && cells.is_power_of_two() && cells <= side,
            "Misaligned grass lattice"
        );
        let mut mask = vec![0; side * side];
        let mut last = 0;
        for [j, a, b] in lawn {
            ensure!(
                j < side && a < b && b <= side && j * side + a >= last,
                "Invalid or overlapping lawn runs"
            );
            last = j * side + b;
            mask[j * side + a..last].fill(1);
        }
        let stride = side / cells;
        let mut page = Drape {
            step: grid.step / stride as f64,
            side,
            grid,
            mask,
            posts: vec![u32::MAX; (side + 1) * (side + 1)],
            mesh: Mesh {
                lawn_overlay: true,
                ..Mesh::default()
            },
        };
        for j in (0..side).step_by(stride) {
            for i in (0..side).step_by(stride) {
                page.square(i, j, stride);
            }
        }
        Ok(page.mesh)
    }

    pub(crate) fn generate(self) -> Result<Vec<u8>> {
        let mesh = self.drape()?;
        if mesh.indices[0].is_empty() {
            return Ok(vec![]);
        }
        let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
        let mut bin = Vec::new();
        mesh.write(&mut doc, &mut bin)?;
        encode(&mut doc, &bin)
    }
}

impl Drape {
    fn coverage(&self, i: usize, j: usize, radius: usize) -> f64 {
        let (mut green, mut total) = (0., 0.);
        for v in j.saturating_sub(radius)..(j + radius).min(self.side) {
            for u in i.saturating_sub(radius)..(i + radius).min(self.side) {
                green += f64::from(self.mask[v * self.side + u]);
                total += 1.;
            }
        }
        green / total
    }

    fn post(&mut self, i: usize, j: usize) -> u32 {
        let k = i + (self.side + 1) * j;
        if self.posts[k] != u32::MAX {
            return self.posts[k];
        }
        let [opacity, lift] =
            ground_lawn::evaluate([self.coverage(i, j, 1), self.coverage(i, j, 2)])
                .map(|v| v as f32);
        let x = self.grid.west + self.step * i as f64;
        let z = self.grid.south + self.step * j as f64;
        let h = |u, v| self.grid.sample(u, v);
        let d = self.step;
        let normal = vec3(
            h(x - d, z) - h(x + d, z),
            (2. * d) as f32,
            h(x, z - d) - h(x, z + d),
        )
        .normalize();
        let id = self.mesh.points.len() as u32;
        self.mesh.points.push(Point {
            pos: vec3(x as f32, h(x, z) + lift, z as f32),
            normal,
            weight: vec2(opacity, 1.),
        });
        self.posts[k] = id;
        id
    }

    fn square(&mut self, i: usize, j: usize, n: usize) {
        let mut all = true;
        let mut any = false;
        for row in j..j + n {
            let k = row * self.side + i;
            let line = &self.mask[k..k + n];
            any |= line.contains(&1);
            all &= !line.contains(&0);
        }
        if !any {
            return;
        }
        // Interior squares can collapse only if the entire filter footprint
        // is green, including the middle of each side next to an indentation.
        if all
            && (n == 1
                || (j.saturating_sub(2)..(j + n + 2).min(self.side)).all(|row| {
                    let k = row * self.side;
                    !self.mask[k + i.saturating_sub(2)..k + (i + n + 2).min(self.side)].contains(&0)
                }))
        {
            let corners = [
                self.post(i, j),
                self.post(i + n, j),
                self.post(i + n, j + n),
                self.post(i, j + n),
            ];
            let [a, b, c, d] = corners;
            if corners
                .iter()
                .any(|&k| self.mesh.points[k as usize].weight.x > 0.)
            {
                self.mesh.indices[0].extend([a, c, b, a, d, c]);
            }
            return;
        }
        let m = n / 2;
        for (x, y) in [(i, j), (i + m, j), (i, j + m), (i + m, j + m)] {
            self.square(x, y, m);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn page() -> Lawn {
        Lawn {
            grid: Raster {
                west: 0.,
                south: 0.,
                step: 64.,
                side: 2,
                heights: vec![3., 20., 8., 41.],
            },
            side: 16,
            lawn: (0..16).map(|j| [j, 0, 16]).collect(),
        }
    }
    #[test]
    fn solid_park_collapses_to_two_triangles() {
        let mesh = page().drape().unwrap();
        assert_eq!(mesh.points.len(), 4);
        assert_eq!(mesh.indices[0].len(), 6);
        assert!(mesh.indices[1..].iter().all(Vec::is_empty));
    }
    #[test]
    fn edges_stay_above_the_height_triangle_and_out_of_the_road() {
        let mut park = page();
        let mut rows = Vec::new();
        for j in 0..16 {
            rows.extend([[j, 0, 5], [j, 8, 16]]);
        }
        park.lawn = rows;
        let mesh = park.drape().unwrap();
        let opacity = |x| mesh.points.iter().find(|p| p.pos.x == x).unwrap().weight.x;
        assert_eq!(opacity(20.), 0.);
        assert!((0.1..0.9).contains(&opacity(16.)));
        assert_eq!(opacity(12.), 1.);
        let grid = page().grid;
        for face in mesh.indices[0].chunks_exact(3) {
            let mut center = glam::Vec3::ZERO;
            for &id in face {
                center += mesh.points[id as usize].pos / 3.;
            }
            let y = grid.sample(center.x.into(), center.z.into());
            assert!((center.y - y - 0.018).abs() < 1e-4);
            assert!(center.x <= 20. || center.x >= 32.);
        }
    }
    #[test]
    fn missing_or_invalid_runs_do_not_produce_ground() {
        let mut park = page();
        park.lawn.clear();
        assert!(park.generate().unwrap().is_empty());
        let mut park = page();
        park.lawn.push([0, 0, 1]);
        assert!(park.generate().is_err());
    }
}
