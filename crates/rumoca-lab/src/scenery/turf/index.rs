//! Broad phase in patch coordinates. Only rasterize a patch when it enters the window.
use super::{Key, Window, geometry::Root};
use std::collections::BTreeMap;

type Point = [f32; 3];

#[derive(Default)]
pub(super) struct Surface {
    lawn: bool,
    points: Vec<Point>,
    faces: Vec<[u32; 3]>,
    bins: BTreeMap<Key, Vec<u32>>,
    wide: Vec<(u32, Key, Key)>,
}

impl Surface {
    pub fn new(
        lawn: bool,
        positions: &[f32],
        indices: &[u32],
        window: &Window,
    ) -> Result<Self, String> {
        let (points, remainder) = positions.as_chunks::<3>();
        if !remainder.is_empty() || positions.iter().any(|v| !v.is_finite()) {
            return Err("Invalid turf source positions".into());
        }
        let count = if indices.is_empty() {
            points.len()
        } else {
            indices.len()
        };
        if !count.is_multiple_of(3) || indices.iter().any(|&i| i as usize >= points.len()) {
            return Err("Invalid turf source triangle indices".into());
        }
        let mut result = Self {
            lawn,
            points: points.to_vec(),
            ..Self::default()
        };
        for start in (0..count).step_by(3) {
            let face = [0, 1, 2].map(|j| {
                if indices.is_empty() {
                    (start + j) as u32
                } else {
                    indices[start + j]
                }
            });
            result.insert(face, window);
        }
        Ok(result)
    }

    fn insert(&mut self, face: [u32; 3], window: &Window) {
        let [a, b, c] = face.map(|i| self.points[i as usize]);
        if area(a, b, c).abs() < 1e-9 {
            return;
        }
        let id = self.faces.len() as u32;
        self.faces.push(face);
        let pad = if self.lawn { 0. } else { window.margin };
        let range = |axis: usize| {
            let low = a[axis].min(b[axis]).min(c[axis]) - pad;
            let high = a[axis].max(b[axis]).max(c[axis]) + pad;
            (
                (low / window.side).floor() as i32,
                (high / window.side).floor() as i32,
            )
        };
        let (x0, x1) = range(0);
        let (z0, z1) = range(2);
        // Do not expand long road, water or roof triangles into thousands of bins.
        if (1 + i64::from(x1) - i64::from(x0)).saturating_mul(1 + i64::from(z1) - i64::from(z0))
            > 128
        {
            self.wide.push((id, (x0, z0), (x1, z1)));
            return;
        }
        for z in z0..=z1 {
            for x in x0..=x1 {
                self.bins.entry((x, z)).or_default().push(id);
            }
        }
    }

    fn wide_at(&self, (x, z): Key) -> impl Iterator<Item = &u32> {
        self.wide
            .iter()
            .filter_map(move |(id, (x0, z0), (x1, z1))| {
                (*x0 <= x && x <= *x1 && *z0 <= z && z <= *z1).then_some(id)
            })
    }

    fn triangles(&self, key: Key) -> impl Iterator<Item = [Point; 3]> + '_ {
        self.bins
            .get(&key)
            .into_iter()
            .flatten()
            .chain(self.wide_at(key))
            .map(|&id| self.faces[id as usize].map(|i| self.points[i as usize]))
    }

    pub fn touches(&self, key: Key) -> bool {
        self.bins.contains_key(&key) || self.wide_at(key).next().is_some()
    }

    pub fn grows(&self, key: Key, window: &Window) -> bool {
        if !self.lawn {
            return false;
        }
        let bottom = window.eye[1] as f32 * window.side - window.span;
        let top = bottom + 2. * window.span + window.side;
        self.triangles(key)
            .any(|tri| tri.iter().any(|v| v[1] >= bottom) && tri.iter().any(|v| v[1] <= top))
    }

    pub fn sample(&self, key: Key, window: &Window, roots: &mut [Root]) {
        let margin = if self.lawn { 0. } else { window.margin };
        let (x, z) = (key.0 as f32 * window.side, key.1 as f32 * window.side);
        let pitch = window.side / window.steps as f32;
        for [a, b, c] in self.triangles(key) {
            let cells = |axis: usize, start: f32| {
                let lo = a[axis].min(b[axis]).min(c[axis]) - margin;
                let hi = a[axis].max(b[axis]).max(c[axis]) + margin;
                let first = ((lo - start) / pitch).floor() as usize;
                let end = (((hi - start) / pitch).floor() + 1.) as usize;
                first..end.min(window.steps as usize)
            };
            let columns = cells(0, x);
            if columns.is_empty() {
                continue;
            }
            let face = Face::new(a, b, c, margin);
            for row in cells(2, z) {
                let start = row * window.steps as usize;
                for root in &mut roots[start + columns.start..start + columns.end] {
                    face.apply(root, self.lawn);
                }
            }
        }
    }
}

fn area(a: Point, b: Point, p: Point) -> f32 {
    (b[0] - a[0]) * (p[2] - a[2]) - (b[2] - a[2]) * (p[0] - a[0])
}

struct Face {
    points: [Point; 3],
    tolerance: [f32; 3],
    inverse: f32,
}

impl Face {
    fn new(a: Point, b: Point, c: Point, margin: f32) -> Self {
        let inverse = 1. / area(a, b, c);
        let tolerance = [(b, c), (c, a), (a, b)]
            .map(|(s, t)| -margin * inverse.abs() * (s[0] - t[0]).hypot(s[2] - t[2]));
        Self {
            points: [a, b, c],
            tolerance,
            inverse,
        }
    }

    fn apply(&self, root: &mut Root, lawn: bool) {
        if root.masked {
            return;
        }
        let [a, b, c] = self.points;
        let point = [root.x, 0., root.z];
        let weight =
            [area(b, c, point), area(c, a, point), area(a, b, point)].map(|a| a * self.inverse);
        if (0..3).any(|i| weight[i] < self.tolerance[i]) {
            return;
        }
        if lawn {
            let y = a[1] + weight[1] * (b[1] - a[1]) + weight[2] * (c[1] - a[1]);
            root.y = root.y.max(y);
        } else {
            root.masked = true;
        }
    }
}
