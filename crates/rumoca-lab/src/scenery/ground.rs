//! Indexed ENU mesh batches for the surface, origin axes and regular divisions.
use crate::projection::scene_projection;
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

scene_projection!(layout, "ground_layout");
scene_projection!(stripe, "ground_stripe");
scene_projection!(paint, "ground_paint");

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct GroundPart {
    positions: Vec<[f32; 3]>,
    indices: Vec<u32>,
    color: [f32; 3],
}

impl GroundPart {
    fn new(layer: u8, rgb: Option<u32>) -> Result<Self, String> {
        let [_, r, g, b] = rgb.unwrap_or_default().to_be_bytes();
        let channels = paint::sample(
            &[
                layer.into(),
                rgb.is_some().into(),
                r.into(),
                g.into(),
                b.into(),
            ],
            ["red", "green", "blue"],
        )?;
        Ok(Self {
            positions: Vec::new(),
            indices: Vec::new(),
            color: channels.map(|c| c as f32),
        })
    }

    fn quad(&mut self, x: [f32; 2], y: [f32; 2], z: f32) {
        let start = self.positions.len() as u32;
        self.positions.extend([
            [x[0], y[0], z],
            [x[1], y[0], z],
            [x[1], y[1], z],
            [x[0], y[1], z],
        ]);
        self.indices.extend([0, 1, 2, 0, 2, 3].map(|i| start + i));
    }

    pub fn vertices(&self) -> &[[f32; 3]] {
        &self.positions
    }

    pub fn normals(&self) -> Vec<[f32; 3]> {
        vec![[0., 0., 1.]; self.positions.len()]
    }

    pub fn triangles(&self) -> &[u32] {
        &self.indices
    }

    pub fn rgb(&self) -> [f32; 3] {
        self.color
    }
}

/// No pack dimensions selects the interactive reference grid. A pack can
/// request a floor alone by specifying its size and omitting the grid.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = groundMesh))]
pub fn ground_mesh(
    size: Option<f64>,
    span: Option<f64>,
    spacing: Option<f64>,
    floor: Option<u32>,
    center: Option<u32>,
    lines: Option<u32>,
) -> Result<Vec<GroundPart>, String> {
    let settings = [
        size.is_some().into(),
        size.unwrap_or_default(),
        span.unwrap_or_default(),
        spacing.unwrap_or_default(),
    ];
    if !settings.iter().all(|&v| (v as f32).is_finite()) {
        return Err("Invalid ground dimensions".into());
    }
    let [radius, grid, count, pitch, base, z] = layout::sample(
        &settings,
        [
            "floorRadius",
            "gridRadius",
            "divisions",
            "pitch",
            "floorZ",
            "lineZ",
        ],
    )?;
    let edge = [-(radius as f32), radius as f32];
    let mut surface = GroundPart::new(0, floor)?;
    surface.quad(edge, edge, base as f32);
    let mut parts = vec![surface];
    if count < 0. {
        return Ok(parts);
    }
    parts.push(GroundPart::new(1, center.or(lines))?);
    if count > 0. {
        parts.push(GroundPart::new(2, lines)?);
    }
    let extent = [-(grid as f32), grid as f32];
    let count = count as i32;
    for i in -count..=count {
        let width = stripe::sample(&[i.into(), pitch], ["low", "high"])?.map(|v| v as f32);
        let part = &mut parts[if i == 0 { 1 } else { 2 }];
        part.quad(extent, width, z as f32);
        part.quad(width, extent, z as f32);
    }
    Ok(parts)
}

#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
impl GroundPart {
    #[wasm_bindgen(getter)]
    pub fn position(&self) -> Vec<f32> {
        self.positions.as_flattened().to_vec()
    }
    #[wasm_bindgen(getter)]
    pub fn normal(&self) -> Vec<f32> {
        self.normals().into_flattened()
    }
    #[wasm_bindgen(getter)]
    pub fn triangle(&self) -> Vec<u32> {
        self.indices.clone()
    }
    #[wasm_bindgen(getter)]
    pub fn color(&self) -> Vec<f32> {
        let [r, g, b] = self.color;
        vec![r, g, b, 1.]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reference_grid_centres_axes_and_stops_on_a_whole_division() {
        let grid = ground_mesh(None, None, Some(3.), None, None, None).unwrap();
        assert_eq!(grid.len(), 3);
        assert_eq!(grid[0].positions[0], [-512., -512., -0.012]);
        assert_eq!(grid[1].positions.len(), 8);
        assert_eq!(grid[1].positions[0], [-255., -0.025, -0.002]);
        assert_eq!(grid[2].positions.len(), 2 * 85 * 8);
        assert!(grid[1].rgb()[0] > grid[2].rgb()[0]);
        for batch in grid {
            for tri in batch.indices.chunks_exact(3) {
                let [a, b, c] = [0, 1, 2].map(|i| batch.positions[tri[i] as usize]);
                assert!((b[0] - a[0]) * (c[1] - a[1]) > (b[1] - a[1]) * (c[0] - a[0]));
            }
        }
    }

    #[test]
    fn packs_can_omit_the_grid_or_override_the_reference_paint() {
        let floor = |size, step| {
            ground_mesh(Some(3000.), size, step, Some(0xff0000), None, Some(255)).unwrap()
        };
        assert_eq!(floor(None, None).len(), 1);
        assert_eq!(floor(Some(300.), Some(0.)).len(), 1);
        let grid = floor(Some(300.), Some(1.));
        assert_eq!(grid[0].positions[2], [1500., 1500., -0.012]);
        assert_eq!(grid[0].rgb(), [1., 0., 0.]);
        assert_eq!(grid[1].rgb(), [0., 0., 1.]);
        assert_eq!(grid[2].positions.len(), 2 * 150 * 8);
        assert_eq!(
            floor(Some(10000.), Some(0.01))[2].positions.len(),
            2 * 500 * 8
        );
    }
}
