//! Static ENU geometry streamed into a Modelica placement's input window.
use std::cmp::Ordering;

#[cfg(any(feature = "scene", not(target_arch = "wasm32")))]
pub mod ground;
pub mod shore;
#[cfg(any(feature = "scene", not(target_arch = "wasm32")))]
pub mod turf;

type Row = [f64; 7];
type Point = [f64; 3];

const RADIUS: f64 = 24.0;
const REFRESH: f64 = 0.5;

pub fn placement_rows<'a>(inputs: impl Iterator<Item = &'a str>) -> usize {
    inputs
        .filter(|key| key.starts_with("placedObstacles[") && key.ends_with(",7]"))
        .count()
}

fn compare(a: &Row, b: &Row) -> Ordering {
    a.iter()
        .zip(b)
        .map(|(x, y)| x.total_cmp(y))
        .find(|order| !order.is_eq())
        .unwrap_or(Ordering::Equal)
}

fn outside(offset: Point, extent: Point) -> f64 {
    (0..3)
        .map(|i| (offset[i].abs() - extent[i]).max(0.).powi(2))
        .sum()
}

fn gap_squared([x, y, z]: Point, [east, north, up, hx, hy, hz, yaw]: Row) -> f64 {
    let (s, c) = yaw.sin_cos();
    let (dx, dy) = (x - east, y - north);
    outside([dx * c + dy * s, dy * c - dx * s, z - up], [hx, hy, hz])
}

struct Node {
    center: Point,
    extent: Point,
    children: Option<Box<[Node; 2]>>,
}

impl Node {
    fn build(rows: &mut [Row]) -> Self {
        let mut min = [f64::INFINITY; 3];
        let mut max = [f64::NEG_INFINITY; 3];
        for &[x, y, z, hx, hy, hz, yaw] in rows.iter() {
            let (s, c) = yaw.sin_cos();
            let ext = [hx * c.abs() + hy * s.abs(), hx * s.abs() + hy * c.abs(), hz];
            for (i, value) in [x, y, z].into_iter().enumerate() {
                min[i] = min[i].min(value - ext[i]);
                max[i] = max[i].max(value + ext[i]);
            }
        }
        let center = std::array::from_fn(|i| (max[i] + min[i]) * 0.5);
        let extent: Point = std::array::from_fn(|i| (max[i] - min[i]) * 0.5);
        let children = (rows.len() > 16).then(|| {
            let axis = (0..3)
                .max_by(|&a, &b| extent[a].total_cmp(&extent[b]))
                .unwrap_or(0);
            let mid = rows.len() / 2;
            rows.select_nth_unstable_by(mid, |a, b| {
                a[axis].total_cmp(&b[axis]).then_with(|| compare(a, b))
            });
            let (left, right) = rows.split_at_mut(mid);
            Box::new([Self::build(left), Self::build(right)])
        });
        Self {
            center,
            extent,
            children,
        }
    }

    fn query(&self, rows: &[Row], point: Point, range2: f64, dst: &mut Vec<Row>) {
        let delta = std::array::from_fn(|i| point[i] - self.center[i]);
        if outside(delta, self.extent) > range2 {
            return;
        }
        if let Some(children) = &self.children {
            let (left, right) = rows.split_at(rows.len() / 2);
            children[0].query(left, point, range2, dst);
            children[1].query(right, point, range2, dst);
        } else {
            dst.extend(
                rows.iter()
                    .copied()
                    .filter(|r| gap_squared(point, *r) <= range2),
            );
        }
    }
}

#[derive(Default)]
pub struct Scenery {
    radius: f64,
    capacity: usize,
    rows: Vec<Row>,
    root: Option<Node>,
    last: Option<Point>,
    active: Vec<Row>,
    pending: Vec<Row>,
}

impl Scenery {
    pub fn build(capacity: usize, rows: impl IntoIterator<Item = Row>) -> Result<Self, String> {
        if capacity == 0 {
            return Ok(Self::default());
        }
        let mut rows: Vec<_> = rows.into_iter().collect();
        for (i, row) in rows.iter().enumerate() {
            if row.iter().any(|v| !v.is_finite()) || row[3..6].iter().any(|x| *x <= 0.) {
                return Err(format!("Invalid static solid at scenery row {}", i + 1));
            }
        }
        rows.sort_unstable_by(compare);
        rows.dedup();
        let root = (!rows.is_empty()).then(|| Node::build(&mut rows));
        Ok(Self {
            radius: RADIUS,
            capacity,
            rows,
            root,
            ..Self::default()
        })
    }

    pub fn with_radius(mut self, radius: Option<f64>) -> Result<Self, String> {
        if let Some(r) = radius {
            if !r.is_finite() || r <= REFRESH {
                return Err("Invalid scenery radius".into());
            }
            self.radius = r;
        }
        Ok(self)
    }

    /// Keep the last published page until the next update has cleared stale rows.
    pub fn replace_rows(&mut self, rows: &[Row]) -> Result<(), String> {
        let next = Self::build(self.capacity, rows.iter().copied())?;
        self.rows = next.rows;
        self.root = next.root;
        self.last = None;
        Ok(())
    }

    pub fn active_count(&self) -> usize {
        self.active.len()
    }

    /// Exactly the rows sent to placedObstacles, including the sub-metre refresh hysteresis.
    pub fn active(&self) -> &[[f64; 7]] {
        &self.active
    }

    pub fn reset(&mut self) {
        self.last = None;
    }

    pub fn update(&mut self, point: Point, inputs: &mut Vec<(String, f64)>) -> Result<(), String> {
        let Some(root) = &self.root else {
            self.pending.clear();
            self.write_changes(inputs);
            self.active.clear();
            return Ok(());
        };
        if point.iter().any(|v| !v.is_finite()) {
            return Err("Nonfinite placement position".into());
        }
        if self.last.is_some_and(|old| {
            (0..3).map(|i| (old[i] - point[i]).powi(2)).sum::<f64>() < REFRESH * REFRESH
        }) {
            return Ok(());
        }
        self.pending.clear();
        root.query(
            &self.rows,
            point,
            self.radius * self.radius,
            &mut self.pending,
        );
        if self.pending.len() > self.capacity {
            return Err(format!(
                "{} nearby solids need more than {} placedObstacles rows",
                self.pending.len(),
                self.capacity
            ));
        }
        self.write_changes(inputs);
        std::mem::swap(&mut self.active, &mut self.pending);
        self.last = Some(point);
        Ok(())
    }
    fn write_changes(&self, inputs: &mut Vec<(String, f64)>) {
        let full = self.last.is_none();
        for i in 0..self.active.len().max(self.pending.len()) {
            let prev = self.active.get(i).unwrap_or(&[0.; 7]);
            let next = self.pending.get(i).unwrap_or(&[0.; 7]);
            let changes = next
                .iter()
                .copied()
                .enumerate()
                .filter(|&(j, value)| prev[j] != value || (full && value != 0.));
            for (j, value) in changes {
                inputs.push((format!("placedObstacles[{},{}]", i + 1, j + 1), value));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::f64::consts::FRAC_PI_2;

    const GATE: Row = [0., 0., 1., 2., 3., 1., 0.];

    #[test]
    fn query_matches_exhaustive_search_independent_of_tile_order() {
        let rows = (0..1000)
            .map(|i| {
                [
                    ((i * 163) % 300) as f64,
                    (i / 5) as f64,
                    (i % 6) as f64,
                    0.7,
                    1. + (i % 12) as f64,
                    0.3,
                    i as f64,
                ]
            })
            .collect::<Vec<_>>();
        let mut index = Scenery::build(1000, rows.clone()).unwrap();
        let mut reverse = Scenery::build(1000, rows.iter().rev().copied()).unwrap();
        for x in 0..100 {
            let point = [3. * x as f64, (x * 17 % 200) as f64, 7.];
            let mut a = Vec::new();
            let mut b = Vec::new();
            index.update(point, &mut a).unwrap();
            reverse.update(point, &mut b).unwrap();
            assert_eq!(a, b);
            let mut expected = rows
                .iter()
                .copied()
                .filter(|r| gap_squared(point, *r) <= RADIUS * RADIUS)
                .collect::<Vec<_>>();
            let mut actual = index.active.clone();
            expected.sort_unstable_by(compare);
            actual.sort_unstable_by(compare);
            assert_eq!(expected, actual);
        }
    }

    #[test]
    fn includes_rotated_long_walls_but_excludes_overpasses_and_clear_sides() {
        let mut wall = GATE;
        wall[1] = 100.;
        wall[3] = 100.;
        wall[6] = FRAC_PI_2;
        let mut bridge = GATE;
        bridge[2] = 40.;
        let mut parallel = wall;
        parallel[6] = 0.;
        let mut index = Scenery::build(1, [wall, bridge, parallel, wall]).unwrap();
        index.update([0.; 3], &mut Vec::new()).unwrap();
        assert_eq!(index.active, [wall]);
    }

    #[test]
    fn resends_on_reset_and_clears_vacated_slots() {
        let mut index = Scenery::build(1, [GATE]).unwrap();
        let mut inputs = Vec::new();
        index.update([0.; 3], &mut inputs).unwrap();
        let first = std::mem::take(&mut inputs);
        assert_eq!(first.len(), 4);
        assert_eq!(first[0], ("placedObstacles[1,3]".into(), 1.));
        index.update([0.1; 3], &mut inputs).unwrap();
        assert!(inputs.is_empty());
        index.reset();
        index.update([0.; 3], &mut inputs).unwrap();
        assert_eq!(inputs, first);
        inputs.clear();
        index.update([0., 99., 0.], &mut inputs).unwrap();
        assert_eq!(inputs.len(), first.len());
        assert!(inputs.iter().all(|(_, x)| *x == 0.));
    }

    #[test]
    fn smaller_page_for_a_compact_body_preserves_contact_candidates() {
        let mut adjacent = GATE;
        adjacent[0] = 5.;
        let mut page = Scenery::build(1, [GATE, adjacent])
            .unwrap()
            .with_radius(Some(1.4))
            .unwrap();
        page.update([0.; 3], &mut Vec::new()).unwrap();
        assert_eq!(page.active, [GATE]);
        page.update([5., 0., 0.], &mut Vec::new()).unwrap();
        assert_eq!(page.active, [adjacent]);
    }

    #[test]
    fn bad_geometry_and_overflow_leave_last_page_intact() {
        assert!(Scenery::build(1, [[0.; 7]]).is_err());
        assert!(Scenery::build(1, [[f64::NAN; 7]]).is_err());
        let mut second = GATE;
        second[0] = 32.;
        let mut index = Scenery::build(1, [GATE, second]).unwrap();
        index.update([0.; 3], &mut Vec::new()).unwrap();
        let mut edits = Vec::new();
        assert!(index.update([16., 0., 0.], &mut edits).is_err());
        assert_eq!(index.active, [GATE]);
        assert!(edits.is_empty());
        index.update([33., 0., 0.], &mut edits).unwrap();
        assert_eq!(edits, [("placedObstacles[1,1]".to_string(), 32.)]);
        assert_eq!(
            placement_rows(["k", "placedObstacles[1,1]", "placedObstacles[1,7]"].into_iter()),
            1
        );
    }
}
