//! Append an existing survey tile to the same material batches as runtime patches.
use super::{CELLS_PER_TILE, Cover};
use crate::patch::{Point, tessellate};
use crate::preview::{
    Tile,
    surface::{EXTENT, Grid},
};
use anyhow::Result;
use glam::{Vec3, vec3};
use serde_json::Value;

impl Cover {
    fn point(&self, grid: &Grid, i: usize, j: usize) -> Point {
        let [x, z] = [i, j].map(|k| grid.size * (k as f32 / (2 * EXTENT) as f32 - 0.5));
        let pos = vec3(x, grid.at(x, z), z);
        let normals = |a, b| Vec3::from_array(grid.normal([a, b]));
        let normal = (normals(i / 2, j / 2) + normals(i.div_ceil(2), j.div_ceil(2))).normalize();
        let weight = self.0[j * super::SIDE + i];
        Point {
            pos,
            normal,
            weight,
        }
    }

    pub(in crate::preview) fn append(
        &self,
        tile: &Tile,
        grid: &Grid,
        doc: &mut Value,
        bin: &mut Vec<u8>,
    ) -> Result<()> {
        tessellate(
            CELLS_PER_TILE,
            |i, j| {
                self.point(
                    grid,
                    tile.x * CELLS_PER_TILE + i,
                    tile.y * CELLS_PER_TILE + j,
                )
            },
            doc,
            bin,
        )
    }
}
