//! Transform mesh bounds, normal matrices and thin-drawable coverage in one
//! batch. Scene matrices stay double precision until the GPU upload boundary.
use super::{RayHierarchy, STRIDE};
use crate::projection::scene_projection;
use glam::{DMat4, DVec3, DVec4};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

scene_projection!(grid, "ray_grid");
scene_projection!(segment, "ray_segment");
scene_projection!(span, "ray_span");

const ROW: usize = 32;

pub(super) fn world_bounds(row: &[f64], target: &mut [f32]) {
    for axis in 0..3 {
        let mut low = row[12 + axis];
        let mut high = low;
        for component in 0..3 {
            let scale = row[4 * component + axis];
            let a = scale * row[16 + component];
            let b = scale * row[20 + component];
            low += a.min(b);
            high += a.max(b);
        }
        // Include rounding in the GPU's f32 world-space transform.
        let padding = high.abs().max(low.abs()).max(1.) * 2e-6;
        target[axis] = (low - padding) as f32;
        target[axis + 4] = (high + padding) as f32;
        target[axis + 8] = ((low + high) * 0.5) as f32;
    }
}

fn screen_bounds(project: DMat4, row: &[f64], near: f64) -> [f32; 4] {
    let mut limits = [
        f64::INFINITY,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NEG_INFINITY,
    ];
    for i in 0..8 {
        let corner = DVec4::new(
            row[24 + 3 * (i & 1)],
            row[25 + 3 * ((i >> 1) & 1)],
            row[26 + 3 * ((i >> 2) & 1)],
            1.,
        );
        let clip = project * corner;
        if clip.w >= near {
            let x = clip.x / clip.w;
            let y = clip.y / clip.w;
            limits[0] = limits[0].min(x);
            limits[1] = limits[1].min(y);
            limits[2] = limits[2].max(x);
            limits[3] = limits[3].max(y);
        }
    }
    if limits[0].is_infinite() {
        return [1., 1., -1., -1.];
    }
    limits.map(|v| v as f32)
}

struct Coverage<'a> {
    layout: [f64; 5],
    tiles: &'a mut [f32],
}

impl Coverage<'_> {
    fn mark(&mut self, bounds: [f64; 4], path: bool) -> Result<(), String> {
        let [x0, y0, x1, y1] = bounds;
        let [width, height, tile, columns, rows] = self.layout;
        let [left, top, right, bottom] = span::sample(
            &[
                x0,
                y0,
                x1,
                y1,
                path.into(),
                width,
                height,
                tile,
                columns,
                rows,
            ],
            ["left", "top", "right", "bottom"],
        )?
        .map(|n| n as usize);
        if left < right {
            for row in top..bottom {
                let base = row * columns as usize;
                // These words share the frame upload but bind as array<u32>.
                self.tiles[base + left..base + right].fill(f32::from_bits(1));
            }
        }
        Ok(())
    }

    fn drawable(
        &mut self,
        project: DMat4,
        near: f64,
        row: &[f64; ROW],
        target: &mut [f32],
        paths: &mut &[f32],
    ) -> Result<(), String> {
        if row[30] != 0. {
            let screen = screen_bounds(project, row, near);
            target[12..16].copy_from_slice(&screen);
            self.mark(screen.map(f64::from), false)?;
        }
        let len = row[31] as usize;
        if !len.is_multiple_of(3) || len as f64 != row[31] {
            return Err("Invalid ray coverage path".into());
        }
        let path = paths
            .split_off(..len)
            .ok_or("Truncated ray coverage path")?;
        let (vertices, _) = path.as_chunks::<3>();
        let mut points = vertices
            .iter()
            .map(|p| project * DVec3::from_array(p.map(f64::from)).extend(1.));
        let Some(mut a) = points.next() else {
            return Ok(());
        };
        for b in points {
            let bounds = segment::sample(
                &[a.x, a.y, a.w, b.x, b.y, b.w, near],
                ["x0", "y0", "x1", "y1"],
            )?;
            self.mark(bounds, true)?;
            a = b;
        }
        Ok(())
    }
}

fn frame_buffer(count: usize, width: u32, height: u32) -> Result<(Vec<f32>, [f64; 5]), String> {
    let pixels = [f64::from(width), f64::from(height)];
    let [tile, columns, rows, dx, dy] =
        grid::sample(&pixels, ["tile", "columns", "rows", "stepX", "stepY"])?;
    let offset = count * (STRIDE + ROW);
    let len = (columns as usize)
        .checked_mul(rows as usize)
        .and_then(|n| n.checked_add(offset + 3))
        .ok_or("Ray frame size overflow")?;
    let mut out = Vec::new();
    out.try_reserve_exact(len)
        .map_err(|_| "Ray frame too large")?;
    out.resize(len, 0.);
    out[offset..offset + 3].copy_from_slice(&[dx as f32, dy as f32, columns as f32]);
    Ok((out, [pixels[0], pixels[1], tile, columns, rows]))
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl RayHierarchy {
    /// Tile edge for the ray pipeline specialization constant.
    pub fn coverage_tile() -> Result<u32, String> {
        Ok(grid::sample(&[1., 1.], ["tile"])?[0] as u32)
    }

    /// Rows hold a world matrix, local root bound, optional instrument box
    /// and a scalar count in the concatenated xyz path stream. The output
    /// packs BVH bounds, world/inverse pairs, three uniforms and u32 tile flags.
    pub fn frame(
        rows: &[f64],
        eye: &[f64],
        project: &[f64],
        near: f64,
        mut paths: &[f32],
        width: u32,
        height: u32,
    ) -> Result<Vec<f32>, String> {
        let (rows, remainder) = rows.as_chunks::<ROW>();
        if !remainder.is_empty()
            || !matches!(eye.len(), 0 | 3)
            || project.len() != 16
            || !near.is_finite()
            || near <= 0.
        {
            return Err("Invalid ray frame inputs".into());
        }
        let count = rows.len();
        let offset = if eye.is_empty() {
            DVec3::ZERO
        } else {
            DVec3::from_slice(eye)
        };
        let project = DMat4::from_cols_slice(project);
        let (mut out, layout) = frame_buffer(count, width, height)?;
        let (bounds, tail) = out.split_at_mut(count * STRIDE);
        let (matrices, coverage) = tail.split_at_mut(count * ROW);
        let mut mask = Coverage {
            layout,
            tiles: &mut coverage[3..],
        };
        for (i, row) in rows.iter().enumerate() {
            let target = &mut bounds[i * STRIDE..];
            world_bounds(row, target);
            let mut world = DMat4::from_cols_slice(row);
            if row[30] != 0. || row[31] != 0. {
                mask.drawable(project * world, near, row, target, &mut paths)?;
            }
            let inverse = if world.determinant() == 0. {
                DMat4::ZERO
            } else {
                world.inverse()
            };
            world.w_axis -= offset.extend(0.);
            let packed = &mut matrices[i * ROW..];
            world.as_mat4().write_cols_to_slice(packed);
            inverse.as_mat4().write_cols_to_slice(&mut packed[16..]);
        }
        if !paths.is_empty() {
            return Err("Unused ray coverage points".into());
        }
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn keeps_relative_motion_and_projects_thin_drawables_before_rounding() {
        let mut row = [0.; ROW];
        let x = 1e7;
        let world = DMat4::from_translation(DVec3::new(x + 0.125, 0., 0.));
        world.write_cols_to_slice(&mut row);
        row[24..31].copy_from_slice(&[-0.5, -0.5, 0., 0.5, 0.5, 0., 1.]);
        let view = world.inverse().to_cols_array();
        let packed = RayHierarchy::frame(&row, &[x, 0., 0.], &view, 0.1, &[], 64, 64).unwrap();
        assert_eq!(&packed[12..16], &[-0.5, -0.5, 0.5, 0.5]);
        assert_eq!(packed[STRIDE + 12], 0.125);
        assert!(packed[0] < x as f32 && packed[4] > x as f32);
        assert!(RayHierarchy::frame(&row[..31], &[], &view, 0.1, &[], 64, 64).is_err());
        assert!(RayHierarchy::frame(&row, &[0.], &view, 0.1, &[], 64, 64).is_err());
        assert!(RayHierarchy::frame(&row, &[], &view[..12], 0.1, &[], 64, 64).is_err());
    }

    #[test]
    fn panels_and_paths_keep_their_distinct_far_edge_rules() {
        let mut row = [0.; ROW];
        let view = DMat4::IDENTITY.to_cols_array();
        row[..16].copy_from_slice(&view);
        row[24..].copy_from_slice(&[0., 0., 0., 0.21875, 0., 0., 1., 0.]);
        let sample = |row: &[f64], points: &[f32]| {
            let frame = RayHierarchy::frame(row, &[], &view, 0.25, points, 64, 64).unwrap();
            let base = STRIDE + ROW + 3 + 3 * 8;
            frame[base..base + 8]
                .iter()
                .map(|n| n.to_bits())
                .collect::<Vec<_>>()
        };
        assert_eq!(RayHierarchy::coverage_tile().unwrap(), 8);
        // Both margins land on pixel 40. Only the cable includes that boundary.
        assert_eq!(sample(&row, &[]), [0, 0, 0, 1, 1, 0, 0, 0]);
        row[30..].copy_from_slice(&[0., 6.]);
        assert_eq!(
            sample(&row, &[0., 0., 0., 0.1875, 0., 0.]),
            [0, 0, 0, 1, 1, 1, 0, 0]
        );
    }

    #[test]
    fn rejects_partial_and_unused_path_records() {
        let view = DMat4::IDENTITY.to_cols_array();
        let mut row = [0.; ROW];
        for count in [3., 5., 6.5, 9., f64::NAN] {
            row[31] = count;
            assert!(RayHierarchy::frame(&row, &[], &view, 0.1, &[0.; 6], 10, 10).is_err());
        }
    }
}
