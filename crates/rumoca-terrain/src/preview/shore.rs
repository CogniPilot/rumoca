//! Intersect the visible survey bed with the water plane. Keep one contact
//! mesh for every visual level, including when no ground tile is resident.
use super::surface::{EXTENT, Grid, STEP, cell_faces};
use anyhow::Result;
use std::{fs, path::Path};

pub(super) const FILE: &str = "shore.json";
type Point = [f32; 2];
pub(super) type Triangle = [Point; 3];

#[derive(Clone, Copy)]
struct Vertex {
    point: Point,
    depth: f32,
}

impl Vertex {
    fn crossing(self, other: Self) -> Point {
        // Interpolate from the wet endpoint in both adjacent faces.
        let (a, b) = if self.depth > 0. {
            (self, other)
        } else {
            (other, self)
        };
        let t = a.depth / (a.depth - b.depth);
        std::array::from_fn(|i| a.point[i] + (b.point[i] - a.point[i]) * t)
    }
}

fn clip(triangle: [Vertex; 3], output: &mut Vec<Triangle>) {
    let mut polygon = [[0.; 2]; 4];
    let mut n = 0;
    let mut previous = triangle[2];
    for next in triangle {
        if (previous.depth > 0.) != (next.depth > 0.) {
            polygon[n] = previous.crossing(next);
            n += 1;
        }
        if next.depth > 0. {
            polygon[n] = next.point;
            n += 1;
        }
        previous = next;
    }
    for i in 2..n {
        let [a, b, c] = [polygon[0], polygon[i - 1], polygon[i]];
        if (b[0] - a[0]) * (c[1] - a[1]) != (b[1] - a[1]) * (c[0] - a[0]) {
            output.push([a, b, c]);
        }
    }
}

fn patch(grid: &Grid, level: f32, x: usize, z: usize, span: usize, output: &mut Vec<Triangle>) {
    let heights = || {
        grid.z
            .chunks_exact(STEP)
            .skip(z)
            .take(span + 1)
            .flat_map(|row| &row[x..=x + span])
    };
    if heights().all(|h| *h >= level) {
        return;
    }
    // Coalesce open water only when every interior and boundary sample is
    // submerged. A dry island between four wet corners must stay dry.
    if span > 1 && heights().any(|h| *h >= level) {
        let half = span / 2;
        for dz in [0, half] {
            for dx in [0, half] {
                patch(grid, level, x + dx, z + dz, half, output);
            }
        }
        return;
    }
    let corners = [[x, z], [x + span, z], [x + span, z + span], [x, z + span]].map(|pixel| {
        let [east, height, south] = grid.position(pixel);
        Vertex {
            point: [east, -south],
            depth: level - height,
        }
    });
    for face in cell_faces(corners) {
        clip(face, output);
    }
}

pub(super) fn write(dir: &Path, grid: &Grid, level: f32) -> Result<()> {
    let mut triangles = Vec::new();
    patch(grid, level, 0, 0, EXTENT, &mut triangles);
    fs::write(dir.join(FILE), serde_json::to_vec(&triangles)?)?;
    Ok(())
}

pub(super) fn pack(triangles: Vec<Triangle>) -> Vec<u8> {
    triangles
        .into_iter()
        .flatten()
        .flatten()
        .flat_map(f32::to_le_bytes)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wet_corners_do_not_hide_a_dry_island() {
        let mut grid = Grid {
            size: EXTENT as f32,
            z: vec![-1.; STEP * STEP],
        };
        let mut tris = vec![];
        patch(&grid, 0., 0, 0, EXTENT, &mut tris);
        assert_eq!(tris.len(), 2);
        let c = EXTENT / 2;
        grid.z[c * STEP + c] = 1.;
        tris.clear();
        patch(&grid, 0., 0, 0, EXTENT, &mut tris);
        let twice_area = tris
            .iter()
            .map(|&[a, b, c]| (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]));
        // The six triangles around the peak each lose a quarter of their area.
        assert_eq!(
            twice_area.map(f64::from).sum::<f64>(),
            2. * (EXTENT * EXTENT) as f64 - 1.5
        );
        assert!(tris.iter().flatten().all(|p| *p != [0., 0.]));
        assert!(tris.iter().flatten().any(|p| *p == [0.5, -0.5]));
        assert_eq!(pack(tris.clone()).len(), 24 * tris.len());
    }
}
