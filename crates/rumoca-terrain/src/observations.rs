//! Aerial features and independent LiDAR labels sampled at pixel centres.
use crate::{Grid, Photo, Site};
use geo::{Area, BoundingRect, Buffer, Centroid, Contains, MinimumRotatedRect, Point, Polygon};

#[derive(Debug, Clone)]
pub struct Observation {
    pub input: [f64; 16],
    pub roof: [f32; 3],
    pub reference: Option<[f64; 2]>,
}

pub fn quantile(sorted: &[f64], fraction: f64) -> f64 {
    let pos = (sorted.len() - 1) as f64 * fraction;
    let a = sorted[pos.floor() as usize];
    a + (sorted[pos.ceil() as usize] - a) * pos.fract()
}

struct Window {
    x: std::ops::Range<usize>,
    y: std::ops::Range<usize>,
    west: f64,
    north: f64,
    dx: f64,
    dy: f64,
}

impl Window {
    fn new(site: &Site, poly: &Polygon, margin: f64, width: usize, height: usize) -> Option<Self> {
        let [west, south, east, north] = site.bounds;
        let dx = (east - west) / width as f64;
        let dy = (north - south) / height as f64;
        let b = poly.bounding_rect()?;
        let x0 = ((b.min().x - west - margin) / dx) as usize;
        let x1 = ((b.max().x - west + margin) / dx) as usize + 1;
        let y0 = ((north - b.max().y - margin) / dy) as usize;
        let y1 = ((north - b.min().y + margin) / dy) as usize + 1;
        Some(Self {
            x: x0..x1.min(width),
            y: y0..y1.min(height),
            west,
            north,
            dx,
            dy,
        })
    }

    fn point(&self, x: usize, y: usize) -> Point {
        Point::new(
            self.west + (x as f64 + 0.5) * self.dx,
            self.north - (y as f64 + 0.5) * self.dy,
        )
    }
}

fn color(samples: &[[f64; 3]]) -> [f64; 3] {
    let clean: Vec<_> = samples
        .iter()
        .copied()
        .filter(|&[r, g, b]| {
            (r + g + b) / 3. > 0.14 && r.max(g).max(b) < 0.98 && 2. * g - r - b < 0.11
        })
        .collect();
    let selected = if clean.len() > 5 { &clean } else { samples };
    std::array::from_fn(|i| {
        let mut channel: Vec<_> = selected.iter().map(|rgb| rgb[i]).collect();
        channel.sort_unstable_by(f64::total_cmp);
        quantile(&channel, 0.5)
    })
}

fn linear(s: f64) -> f32 {
    if s <= 0.04045 {
        (s / 12.92) as f32
    } else {
        ((s + 0.055) / 1.055).powf(2.4) as f32
    }
}

fn count_shadows(halves: [usize; 2], light: f64, total: &mut [f64; 4], dark: &mut [f64; 4]) {
    for side in halves {
        total[side] += 1.;
        dark[side] += f64::from(light < 0.24);
    }
}

pub(crate) fn optical(site: &Site, photo: &Photo, poly: &Polygon) -> Option<([f64; 16], [f32; 3])> {
    let center = poly.centroid()?;
    let rect = poly.minimum_rotated_rect()?;
    let mut sides: Vec<_> = rect
        .exterior()
        .lines()
        .map(|line| line.dx().hypot(line.dy()))
        .collect();
    sides.sort_unstable_by(f64::total_cmp);
    let width = *sides.first()?;
    let length = *sides.last()?;
    let scale = site.scale();
    let area = poly.unsigned_area() * scale * scale;
    if width * scale < 2. || area < 10. {
        return None;
    }
    let crop = Window::new(
        site,
        poly,
        5. / scale,
        photo.width() as usize,
        photo.height() as usize,
    )?;
    let inner = poly.buffer(-0.5 / scale);
    let mut pixels = Vec::new();
    let mut values = Vec::new();
    let mut total = [0.; 4];
    let mut dark = [0.; 4];
    let mut differences = [0.; 2];
    let mut previous = vec![0.; crop.x.len()];
    for y in crop.y.clone() {
        let mut left = 0.;
        for (i, x) in crop.x.clone().enumerate() {
            let p = crop.point(x, y);
            let rgb = photo
                .get_pixel(x as u32, y as u32)
                .0
                .map(|c| f64::from(c) / 255.);
            let light = rgb.iter().sum::<f64>() / 3.;
            if i > 0 {
                differences[1] += (light - left).abs();
            }
            if y > crop.y.start {
                differences[0] += (light - previous[i]).abs();
            }
            previous[i] = light;
            left = light;
            if inner.contains(&p) {
                pixels.push(rgb);
                values.push(light);
            } else if !poly.contains(&p) {
                let halves = [
                    usize::from(p.x() >= center.x()),
                    2 + usize::from(p.y() >= center.y()),
                ];
                count_shadows(halves, light, &mut total, &mut dark);
            }
        }
    }
    if pixels.len() < 8 {
        return None;
    }
    let mean = values.iter().sum::<f64>() / values.len() as f64;
    let std = (values.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / values.len() as f64).sqrt();
    values.sort_unstable_by(f64::total_cmp);
    let rgb = color(&pixels);
    let [w, h] = [crop.x.len() as f64, crop.y.len() as f64];
    let mut input = [
        1.,
        area.ln(),
        (length / width).ln(),
        poly.unsigned_area() / (width * length),
        rgb[0],
        rgb[1],
        rgb[2],
        quantile(&values, 0.1),
        quantile(&values, 0.9),
        std,
        differences[0] / ((h - 1.) * w).max(1.),
        differences[1] / ((w - 1.) * h).max(1.),
        0.,
        0.,
        0.,
        0.,
    ];
    for i in 0..4 {
        input[12 + i] = dark[i] / f64::max(total[i], 1.);
    }
    Some((input, rgb.map(linear)))
}

fn reference(site: &Site, grid: &Grid, poly: &Polygon) -> Option<[f64; 2]> {
    // Partial roofs are useful in the scenery, but give biased height labels.
    let [w, s, e, n] = site.bounds;
    let b = poly.bounding_rect()?;
    if b.min().x <= w || b.min().y <= s || b.max().x >= e || b.max().y >= n {
        return None;
    }
    let crop = Window::new(site, poly, 0., grid.width, grid.height)?;
    let inner = poly.buffer(-0.65 / site.scale());
    let mut samples = Vec::new();
    let mut count = 0;
    for y in crop.y.clone() {
        for x in crop.x.clone() {
            if !inner.contains(&crop.point(x, y)) {
                continue;
            }
            count += 1;
            let z = grid.surface[y * grid.width + x];
            if (2.0..200.0).contains(&z) {
                samples.push(f64::from(z));
            }
        }
    }
    if samples.len() < 12 || samples.len() * 100 < count * 85 {
        return None;
    }
    samples.sort_unstable_by(f64::total_cmp);
    let [low, mid, upper, peak] = [0.15, 0.5, 0.90, 0.98].map(|p| quantile(&samples, p));
    // Reject mixed surfaces, for example tree crowns over a roof edge.
    if peak - upper > (0.2 * mid).max(1.8) || upper - low > (0.6 * mid).max(5.) {
        return None;
    }
    Some([upper, low])
}

pub fn measure(site: &Site, photo: &Photo, grid: &Grid, poly: &Polygon) -> Option<Observation> {
    let (input, roof) = optical(site, photo, poly)?;
    Some(Observation {
        input,
        roof,
        reference: reference(site, grid, poly),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn missing_lidar_does_not_change_predictors() {
        let site = Site {
            name: "test",
            year: 2016,
            bounds: [0., 0., 20., 20.],
        };
        let photo = Photo::from_pixel(20, 20, image::Rgb([180, 90, 80]));
        let poly = geo::Rect::new([1., 1.], [19., 19.]).to_polygon();
        let mut grid = Grid {
            width: 20,
            height: 20,
            ground: vec![30.; 400],
            surface: vec![7.; 400],
        };
        let full = measure(&site, &photo, &grid, &poly).unwrap();
        let edge = geo::Rect::new([0., 1.], [19., 19.]).to_polygon();
        let partial = measure(&site, &photo, &grid, &edge).unwrap();
        assert_eq!(partial.reference, None);
        grid.surface.fill(f32::NAN);
        let empty = measure(&site, &photo, &grid, &poly).unwrap();
        assert_eq!(full.input, empty.input);
        assert_eq!(full.reference, Some([7.; 2]));
        assert_eq!(empty.reference, None);
        assert!(full.input.into_iter().all(f64::is_finite));
    }
}
