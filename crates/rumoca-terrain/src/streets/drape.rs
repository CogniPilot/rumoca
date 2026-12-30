//! Clip at the highest terrain level's actual triangle boundaries. In ENU the
//! tile diagonal runs NW to SE, so east + north is constant along it.
use super::{Elevation, Line, Mesh, Rgb};
use glam::Vec3;

pub(crate) struct Layer<'a> {
    pub mesh: &'a mut Mesh,
    pub step: f32,
    pub ground: Option<&'a dyn Elevation>,
}

pub(crate) enum Material {
    Plain,
    Asphalt,
    Concrete,
}

impl Layer<'_> {
    pub fn band(&mut self, material: Material, color: Rgb, low: Line, high: Line) {
        let batch = match material {
            Material::Asphalt => &mut self.mesh.asphalt,
            Material::Concrete => &mut self.mesh.concrete,
            Material::Plain => &mut self.mesh.plain,
        };
        let Some(grid) = self.ground else {
            batch.strip(color, low, high);
            return;
        };
        let [a, b] = low;
        let [d, c] = high;
        let mut emit = |face: [Vec3; 3]| {
            if grid.owns(face) {
                batch.tri(color, face.map(|p| p.to_array()));
            }
        };
        let height = |p: Vec3| grid.at(p.x, -p.y);
        partition(&[a, b, c, d].map(Vec3::from), self.step, &height, &mut emit);
    }
}

#[derive(Default)]
struct Polygon {
    // A convex quad gains at most two vertices per pair of parallel cuts.
    points: [Vec3; 12],
    count: usize,
}

impl Polygon {
    fn push(&mut self, p: Vec3) {
        self.points[self.count] = p;
        self.count += 1;
    }
    fn as_slice(&self) -> &[Vec3] {
        &self.points[..self.count]
    }
}

// Compute the intersection from the low end on both sides of a shared edge
// to keep identical floating-point positions in adjacent strips.
fn cut(points: &[Vec3], axis: Vec3, at: f32) -> [Polygon; 2] {
    let mut below = Polygon::default();
    let mut above = Polygon::default();
    let mut last = points[points.len() - 1];
    for &p in points {
        let (u, v) = (last.dot(axis) - at, p.dot(axis) - at);
        if u * v < 0. {
            let hit = if u < 0. {
                last.lerp(p, u / (u - v))
            } else {
                p.lerp(last, v / (v - u))
            };
            below.push(hit);
            above.push(hit);
        }
        if v <= 0. {
            below.push(p);
        }
        if v >= 0. {
            above.push(p);
        }
        last = p;
    }
    [below, above]
}

pub(crate) fn partition(
    points: &[Vec3],
    step: f32,
    height: &impl Fn(Vec3) -> f32,
    emit: &mut impl FnMut([Vec3; 3]),
) {
    let axes = [Vec3::X, Vec3::Y, Vec3::X + Vec3::Y];
    let spans = axes.map(|axis| {
        let values = points.iter().map(|p| f64::from(p.dot(axis)));
        let lo = values.clone().fold(f64::INFINITY, f64::min);
        let hi = values.fold(f64::NEG_INFINITY, f64::max);
        let first = ((lo + 0.0005) / f64::from(step)).floor() as i32 + 1;
        let end = ((hi - 0.0005) / f64::from(step)).ceil() as i32;
        first..end
    });
    split(points, step, &axes, spans, height, emit);
}

// Consume each lattice line once. Recomputing the first line from a clipped
// f32 vertex can rediscover the same diagonal kilometres from the origin.
fn split(
    points: &[Vec3],
    step: f32,
    axes: &[Vec3; 3],
    mut spans: [std::ops::Range<i32>; 3],
    height: &impl Fn(Vec3) -> f32,
    emit: &mut impl FnMut([Vec3; 3]),
) {
    if points.len() < 3 {
        return;
    }
    if let Some(i) = spans.iter().position(|span| !span.is_empty()) {
        let line = spans[i].start + (spans[i].end - spans[i].start) / 2;
        let [low, high] = cut(points, axes[i], line as f32 * step);
        let mut lower = spans.clone();
        lower[i].end = line;
        spans[i].start = line + 1;
        split(low.as_slice(), step, axes, lower, height, emit);
        split(high.as_slice(), step, axes, spans, height, emit);
        return;
    }
    let mut vertices = points.iter().map(|&p| p + Vec3::Z * height(p));
    let (Some(a), Some(mut b)) = (vertices.next(), vertices.next()) else {
        return;
    };
    for c in vertices {
        emit([a, b, c]);
        b = c;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use glam::vec3;
    #[test]
    fn tilted_strip_follows_every_triangle_even_over_a_sharp_ridge() {
        // A piecewise planar surface with breaks in all three lattice directions.
        let ground = |p: Vec3| 203. + p.x.abs() + 0.3 * p.y.abs() + (p.x + p.y - 1.).abs() * 0.8;
        let a = vec3(-1.3, -1.2, 0.095);
        let u = vec3(4.3, 0.9, 0.);
        let v = vec3(-0.6, 2.1, 0.);
        let mut area = 0.;
        let mut count = 0;
        partition(
            &[a, a + u, a + u + v, a + v],
            1.,
            &ground,
            &mut |triangle| {
                let [p, q, r] = triangle;
                area += (q - p).cross(r - p).z * 0.5;
                let c = (p + q + r) / 3.;
                assert!((c.z - ground(c) - 0.095).abs() < 0.0001);
                count += 1;
            },
        );
        assert!(count > 10);
        assert!((area - u.truncate().perp_dot(v.truncate())).abs() < 1e-4);
    }
    #[test]
    fn remote_diagonal_edges_terminate_and_preserve_area() {
        for east in [-6200.3, 5764.1] {
            let a = vec3(east, -1736.9, 0.);
            let u = vec3(26.7, 4.8, 0.);
            let v = vec3(-2.1, 11., 0.);
            let mut area = 0.;
            partition(
                &[a, a + u, a + u + v, a + v],
                14.2827,
                &|_| 0.,
                &mut |[a, b, c]| {
                    area += (b - a).cross(c - a).z * 0.5;
                },
            );
            assert!((area - u.cross(v).z).abs() < 0.03);
        }
    }
    #[test]
    fn cut_preserves_tall_vertical_curb_faces() {
        let low = vec3(-1.2, 0., 0.095);
        let high = low + Vec3::X * 3.;
        let rise = Vec3::Z * 0.145;
        let mut area = 0.;
        partition(
            &[low, high, high + rise, low + rise],
            1.,
            &|p| p.x.abs(),
            &mut |[a, b, c]| {
                area += (b - a).cross(c - a).length() * 0.5;
            },
        );
        assert!((area - 3. * 0.145).abs() < 1e-5);
    }
}
