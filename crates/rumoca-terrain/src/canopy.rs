//! Heuristic visual crowns from coextensive north-up RGB and above-ground LiDAR grids.

use crate::{Grid, Photo, Site};
use geo::{BoundingRect, Intersects, Polygon, Rect};

#[derive(Clone, Copy)]
struct Cells {
    width: usize,
    height: usize,
    dx: f64,
    dy: f64,
}

impl Cells {
    fn window(self, index: usize, metres: f64) -> impl Iterator<Item = usize> {
        let rx = (metres / self.dx).round().max(1.) as usize;
        let ry = (metres / self.dy).round().max(1.) as usize;
        self.neighbors(index, rx, ry)
    }

    fn neighbors(self, index: usize, rx: usize, ry: usize) -> impl Iterator<Item = usize> {
        let (x, y) = (index % self.width, index / self.width);
        (y.saturating_sub(ry)..=(y + ry).min(self.height - 1)).flat_map(move |r| {
            (x.saturating_sub(rx)..=(x + rx).min(self.width - 1)).map(move |c| r * self.width + c)
        })
    }

    fn sample(self, heights: &[f32], x: f64, y: f64) -> f64 {
        if x < 0. || y < 0. || x > (self.width - 1) as f64 || y > (self.height - 1) as f64 {
            return 0.;
        }
        let (i, j) = (x as usize, y as usize);
        let row = |r: usize| {
            let start = r * self.width;
            let left = heights[start + i] as f64;
            let right = heights[start + (i + 1).min(self.width - 1)] as f64;
            left + x.fract() * (right - left)
        };
        row(j) * (1. - y.fract()) + row((j + 1).min(self.height - 1)) * y.fract()
    }
}

// A one-metre Gaussian bridges small gaps between branches. Reflect samples at
// the survey limits so filtering does not artificially lower the outer rows.
fn smooth_axis(field: &[f32], length: usize, stride: usize, spacing: f64) -> Vec<f32> {
    let radius = (4. / spacing).round() as isize;
    let weights: Vec<_> = (-radius..=radius)
        .map(|step| (-0.5 * (spacing * step as f64).powi(2)).exp())
        .collect();
    let total: f64 = weights.iter().sum();
    let n = length as isize;
    let mut out = vec![0.; field.len()];
    for (index, value) in out.iter_mut().enumerate() {
        let position = index / stride % length;
        let start = index - position * stride;
        let mut sum = 0.;
        for (step, weight) in (-radius..=radius).zip(&weights) {
            let x = (position as isize + step).rem_euclid(2 * n);
            let offset = x.min(2 * n - 1 - x) as usize;
            sum += field[start + offset * stride] as f64 * weight;
        }
        *value = (sum / total) as f32;
    }
    out
}

#[derive(Default)]
struct Moments {
    count: usize,
    sum: f64,
    squares: f64,
}

impl Moments {
    fn push(&mut self, value: f64) {
        self.count += 1;
        self.sum += value;
        self.squares += value * value;
    }

    fn deviation(&self) -> f64 {
        let n = self.count as f64;
        (self.squares / n - (self.sum / n).powi(2)).max(0.).sqrt()
    }
}

#[derive(Clone, Copy)]
struct Peak {
    index: usize,
    top: f64,
    radius: f64,
}

// The median distance to the half-height contour across twelve spokes limits
// bias from neighbouring crowns. Cap the result where canopy is continuous.
fn crown_radius(grid: Cells, smooth: &[f32], index: usize, top: f64) -> f64 {
    let x = (index % grid.width) as f64;
    let y = (index / grid.width) as f64;
    let mut lengths = [0u8; 12];
    for (i, length) in lengths.iter_mut().enumerate() {
        let (sin, cos) = (i as f64 * std::f64::consts::FRAC_PI_6).sin_cos();
        for step in 1..=20 {
            let d = step as f64 * 0.5;
            let z = grid.sample(smooth, x + d * cos / grid.dx, y + d * sin / grid.dy);
            if z < 0.5 * smooth[index] as f64 {
                break;
            }
            *length = step;
        }
    }
    lengths.sort_unstable();
    (0.25 * f64::from(lengths[5] + lengths[6] + 1)).min(0.4 * top)
}

// Rasterize just each footprint's bounding box. Include cells crossing the
// outer wall, but preserve courtyards and the concavities of large buildings.
fn buildings(site: &Site, grid: Cells, polygons: &[Polygon<f64>]) -> Vec<bool> {
    let [w, s, e, n] = site.bounds;
    let dx = (e - w) / grid.width as f64;
    let dy = (n - s) / grid.height as f64;
    let mut mask = vec![false; grid.width * grid.height];
    for polygon in polygons {
        let Some(bounds) = polygon.bounding_rect() else {
            continue;
        };
        let cols = |x: f64| ((x - w) / dx).clamp(0., grid.width as f64);
        let rows = |y: f64| ((n - y) / dy).clamp(0., grid.height as f64);
        let left = cols(bounds.min().x) as usize;
        let right = cols(bounds.max().x).ceil() as usize;
        let top = rows(bounds.max().y) as usize;
        let bottom = rows(bounds.min().y).ceil() as usize;
        for row in top..bottom {
            let y = n - dy * row as f64;
            for col in left..right {
                let x = w + dx * col as f64;
                let cell = Rect::new((x, y - dy), (x + dx, y));
                mask[row * grid.width + col] |= polygon.intersects(&cell);
            }
        }
    }
    mask
}

// Count a flat-topped crown once, selecting the centre of its connected peak.
fn collapse(grid: Cells, mut peaks: Vec<bool>) -> Vec<usize> {
    let mut centers = Vec::new();
    let mut stack = Vec::new();
    let mut component = Vec::new();
    for seed in 0..peaks.len() {
        if !std::mem::take(&mut peaks[seed]) {
            continue;
        }
        component.clear();
        stack.push(seed);
        let (mut sx, mut sy) = (0, 0);
        while let Some(i) = stack.pop() {
            component.push(i);
            sx += i % grid.width;
            sy += i / grid.width;
            let adjacent = grid.neighbors(i, 1, 0).chain(grid.neighbors(i, 0, 1));
            stack.extend(adjacent.filter(|&j| std::mem::take(&mut peaks[j])));
        }
        let mean = |sum: usize| (sum as f64 / component.len() as f64).round_ties_even() as usize;
        let center = mean(sy) * grid.width + mean(sx);
        if component.contains(&center) {
            centers.push(center);
        }
    }
    centers
}

fn centers(grid: Cells, surface: &[f32], smooth: &[f32], roofs: &[bool]) -> Vec<usize> {
    // Height interpolation bridges gaps up to 1.5 m. Ignore that margin along
    // roofs and clipped survey boundaries to avoid peaks on tall walls.
    let mx = (1.5 / grid.dx) as usize;
    let my = (1.5 / grid.dy) as usize;
    let mut peaks = vec![false; surface.len()];
    for (i, &z) in smooth.iter().enumerate() {
        if z < 2. || surface[i] <= 0. {
            continue;
        }
        let (x, y) = (i % grid.width, i / grid.width);
        if x < mx || x + mx >= grid.width || y < my || y + my >= grid.height {
            continue;
        }
        peaks[i] = grid.window(i, 2.).all(|j| smooth[j] <= z)
            && grid.neighbors(i, mx, my).all(|j| !roofs[j]);
    }
    collapse(grid, peaks)
}

fn vegetation(grid: Cells, surface: &[f32], photo: &Photo, index: usize) -> Option<f64> {
    let top = grid
        .window(index, 1.)
        .map(|i| surface[i])
        .fold(0f32, f32::max) as f64;
    if top < 3.5 {
        return None;
    }
    let mut elevated = Moments::default();
    let mut total = 0;
    for i in grid.window(index, 2.) {
        total += 1;
        if surface[i] as f64 >= 0.4 * top {
            elevated.push(surface[i] as f64);
        }
    }
    // Several nearby elevated returns distinguish a crown from a wire or pole.
    if (elevated.count as f64) < 0.32 * total as f64 {
        return None;
    }
    let width = photo.width() as usize;
    let height = photo.height() as usize;
    let sx = width as f64 / grid.width as f64;
    let sy = height as f64 / grid.height as f64;
    let pixels = Cells {
        width,
        height,
        dx: grid.dx / sx,
        dy: grid.dy / sy,
    };
    let x = (((index % grid.width) as f64 + 0.5) * sx) as usize;
    let y = (((index / grid.width) as f64 + 0.5) * sy) as usize;
    let mut green = Moments::default();
    let mut excess = 0.;
    for i in pixels.window(y * width + x, 1.5) {
        let [r, g, b] = photo.get_pixel((i % width) as u32, (i / width) as u32).0;
        green.push(f64::from(g));
        excess += f64::from(g) - f64::from(r.max(b));
    }
    // Leaf-off surveys also show brown crowns. Check for branch texture and
    // irregular heights, requiring proportionally more relief on tall returns.
    let leafy = excess > 4. * green.count as f64;
    let woody = green.deviation() > 7. && elevated.deviation() > 0.65_f64.max(0.05 * top);
    (leafy || woody).then_some(top)
}

fn distinct(site: &Site, grid: Cells, mut peaks: Vec<Peak>) -> Vec<[f64; 4]> {
    peaks.sort_by(|a, b| b.top.total_cmp(&a.top));
    let mut occupied = vec![false; grid.width * grid.height];
    let mut result = Vec::new();
    let [west, _, _, north] = site.bounds;
    let scale = site.scale();
    for Peak { index, top, radius } in peaks {
        if occupied[index] || radius < 1.5_f64.max(0.12 * top) {
            continue;
        }
        let (x, y) = (index % grid.width, index / grid.width);
        let east = west + (x as f64 + 0.5) * grid.dx / scale;
        let northing = north - (y as f64 + 0.5) * grid.dy / scale;
        result.push([east, northing, radius, top].map(|v| (v * 100.).round() / 100.));
        // Merge smaller maxima under the same dominant crown.
        let reach = 1.35 * radius;
        for i in grid.window(index, reach) {
            let dx = x.abs_diff(i % grid.width) as f64 * grid.dx;
            let dy = y.abs_diff(i / grid.width) as f64 * grid.dy;
            if dx * dx + dy * dy <= reach * reach {
                occupied[i] = true;
            }
        }
    }
    result.sort_by(|a, b| a[0].total_cmp(&b[0]).then_with(|| a[1].total_cmp(&b[1])));
    result
}

/// Estimate [x, y, crown radius, tree height] in Web Mercator coordinates and ground metres.
pub fn trees(
    site: &Site,
    photo: &Photo,
    grid: &Grid,
    footprints: &[Polygon<f64>],
) -> Vec<[f64; 4]> {
    let [w, s, e, n] = site.bounds;
    let cells = Cells {
        width: grid.width,
        height: grid.height,
        dx: (e - w) * site.scale() / grid.width as f64,
        dy: (n - s) * site.scale() / grid.height as f64,
    };
    let roofs = buildings(site, cells, footprints);
    let surface: Vec<f32> = grid
        .surface
        .iter()
        .zip(&roofs)
        .map(|(&z, &roof)| {
            if !roof && (2.5..=40.).contains(&z) {
                z
            } else {
                0.
            }
        })
        .collect();
    let rows = smooth_axis(&surface, cells.height, cells.width, cells.dy);
    let smooth = smooth_axis(&rows, cells.width, 1, cells.dx);
    let mut peaks = Vec::new();
    for index in centers(cells, &surface, &smooth, &roofs) {
        if let Some(top) = vegetation(cells, &surface, photo, index) {
            let radius = crown_radius(cells, &smooth, index, top);
            peaks.push(Peak { index, top, radius });
        }
    }
    distinct(site, cells, peaks)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn site() -> Site {
        Site {
            name: "sample",
            year: 2018,
            bounds: [0., 0., 80., 80.],
        }
    }

    fn add_crown(surface: &mut [f32], x: usize, y: usize, h: f32) {
        for row in y - 5..=y + 5 {
            for col in x - 5..=x + 5 {
                let r2 = (x as f32 - col as f32).powi(2) + (y as f32 - row as f32).powi(2);
                surface[row * 80 + col] = h * (1. - r2 / 25.).max(0.);
            }
        }
    }

    fn survey() -> Grid {
        let mut surface = vec![0.; 80 * 80];
        for (x, y, h) in [(20, 23, 15.), (60, 30, 10.), (18, 50, 8.)] {
            add_crown(&mut surface, x, y, h);
        }
        for row in 0..80 {
            surface[row * 80 + 70] = 10.;
        }
        surface[55 * 80 + 60] = 28.;
        surface[31 * 80 + 33] = f32::NAN;
        Grid {
            width: 80,
            height: 80,
            surface,
            ground: vec![0.; 80 * 80],
        }
    }

    #[test]
    fn crowns_align_with_photo_and_omit_wire_and_pole() {
        let photo = Photo::from_pixel(240, 240, image::Rgb([75, 150, 55]));
        let grid = survey();
        let result = trees(&site(), &photo, &grid, &[]);
        assert_eq!(
            result,
            [
                [18.5, 29.5, 3.2, 8.],
                [20.5, 56.5, 3.25, 15.],
                [60.5, 49.5, 3.25, 10.]
            ]
        );
        let mask = Rect::new((17., 53.), (24., 61.)).to_polygon();
        assert_eq!(
            trees(&site(), &photo, &grid, &[mask]),
            [result[0], result[2]]
        );
    }

    #[test]
    fn solid_roof_and_empty_cells_do_not_produce_trees() {
        let mut grid = survey();
        let grey = Photo::from_pixel(240, 240, image::Rgb([130; 3]));
        grid.surface.fill(15.);
        assert!(trees(&site(), &grey, &grid, &[]).is_empty());
        grid.surface.fill(f32::NAN);
        assert!(trees(&site(), &grey, &grid, &[]).is_empty());
    }
}
