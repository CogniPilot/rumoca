//! Stackless, two-level ray traversal. The same packed format represents a
//! triangle or the low corner, high corner and centre of an object bound.
mod frame;
mod geometry;
mod sections;
mod selection;
use glam::Vec3;
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

const STRIDE: usize = 24;
const NODE: usize = 8;
const BINS: usize = 8;

#[derive(Clone, Copy)]
struct Bounds {
    lo: Vec3,
    hi: Vec3,
}

impl Bounds {
    const EMPTY: Self = Self {
        lo: Vec3::splat(f32::INFINITY),
        hi: Vec3::splat(f32::NEG_INFINITY),
    };

    fn from_row(row: &[f32]) -> Self {
        let a = Vec3::from_slice(row);
        let b = Vec3::from_slice(&row[4..]);
        let c = Vec3::from_slice(&row[8..]);
        Self {
            lo: a.min(b).min(c),
            hi: a.max(b).max(c),
        }
    }

    fn include(&mut self, other: Self) {
        self.lo = self.lo.min(other.lo);
        self.hi = self.hi.max(other.hi);
    }

    fn area(self) -> f32 {
        let d = self.hi - self.lo;
        d.x * d.y + d.y * d.z + d.z * d.x
    }
}

#[derive(Clone, Copy)]
struct Item {
    bounds: Bounds,
    center: Vec3,
}

impl Item {
    fn new(row: &[f32]) -> Self {
        let center =
            Vec3::from_slice(row) + Vec3::from_slice(&row[4..]) + Vec3::from_slice(&row[8..]);
        Self {
            bounds: Bounds::from_row(row),
            center: center / 3.,
        }
    }
}

#[derive(Clone, Copy)]
struct Bin {
    bounds: Bounds,
    count: u32,
}

impl Bin {
    const EMPTY: Self = Self {
        bounds: Bounds::EMPTY,
        count: 0,
    };

    fn add(&mut self, other: Self) {
        self.bounds.include(other.bounds);
        self.count += other.count;
    }

    fn cost(self) -> f32 {
        if self.count == 0 {
            f32::INFINITY
        } else {
            self.bounds.area() * self.count as f32
        }
    }
}

// Binned surface-area heuristic. A small object far from its neighbours
// should not force rays through a large, mostly empty subtree.
fn partition(items: &[Item], order: &mut [u32], centers: Bounds, eye: Option<Vec3>) -> usize {
    let mut best = f32::INFINITY;
    let mut plane = (0, 0.);
    for axis in 0..3 {
        let extent = centers.hi[axis] - centers.lo[axis];
        if extent <= 0. {
            continue;
        }
        let scale = BINS as f32 / extent;
        let mut bins = [Bin::EMPTY; BINS];
        for &i in order.iter() {
            let item = items[i as usize];
            let index = ((item.center[axis] - centers.lo[axis]) * scale) as usize;
            let bin = &mut bins[index.min(BINS - 1)];
            bin.bounds.include(item.bounds);
            bin.count += 1;
        }
        let mut left = Bin::EMPTY;
        let mut scores = [0.; BINS];
        for (j, bin) in bins.iter().enumerate() {
            left.add(*bin);
            scores[j] = left.cost();
        }
        let mut right = Bin::EMPTY;
        for j in (1..BINS).rev() {
            right.add(bins[j]);
            let score = scores[j - 1] + right.cost();
            if score < best {
                best = score;
                plane = (axis, centers.lo[axis] + j as f32 / scale);
            }
        }
    }
    let (axis, pivot) = plane;
    let reverse = eye.is_some_and(|p| p[axis] >= pivot);
    let mut split = 0;
    for i in 0..order.len() {
        if (items[order[i] as usize].center[axis] < pivot) != reverse {
            order.swap(i, split);
            split += 1;
        }
    }
    if split == 0 || split == order.len() {
        order.len() / 2
    } else {
        split
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct RayHierarchy {
    nodes: Vec<f32>,
    order: Vec<u32>,
    ranges: Vec<(usize, usize)>,
}

struct Builder<'a> {
    items: &'a [Item],
    nodes: Vec<f32>,
    leaf: usize,
    eye: Option<Vec3>,
}

impl Builder<'_> {
    fn build(&mut self, order: &mut [u32], first: usize, depth: usize) {
        let mut bounds = Bounds::EMPTY;
        let mut centers = Bounds::EMPTY;
        for &i in order.iter() {
            let item = self.items[i as usize];
            bounds.include(item.bounds);
            centers.lo = centers.lo.min(item.center);
            centers.hi = centers.hi.max(item.center);
        }
        let base = self.nodes.len();
        self.nodes.extend(bounds.lo.to_array());
        self.nodes.push(first as f32);
        self.nodes.extend(bounds.hi.to_array());
        self.nodes.push(order.len() as f32);
        if order.len() <= self.leaf || depth >= 28 {
            return;
        }
        let split = partition(self.items, order, centers, self.eye);
        let (left, right) = order.split_at_mut(split);
        self.build(left, first, depth + 1);
        // Negative second-child index identifies a branch. A missed branch
        // skips both children with a single read of the escape index.
        self.nodes[base + 7] = -((self.nodes.len() / NODE) as f32);
        self.build(right, first + split, depth + 1);
        self.nodes[base + 3] = (self.nodes.len() / NODE) as f32;
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl RayHierarchy {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(rows: &[f32], leaf: usize, eye: &[f32]) -> Result<Self, String> {
        if !rows.len().is_multiple_of(STRIDE) || leaf == 0 || !matches!(eye.len(), 0 | 3) {
            return Err("Invalid ray hierarchy inputs".into());
        }
        let items: Vec<_> = rows.chunks_exact(STRIDE).map(Item::new).collect();
        let mut order: Vec<_> = (0..items.len() as u32).collect();
        let mut builder = Builder {
            items: &items,
            leaf,
            eye: (!eye.is_empty()).then(|| Vec3::from_slice(eye)),
            nodes: Vec::with_capacity(items.len() * NODE),
        };
        if !order.is_empty() {
            builder.build(&mut order, 0, 0);
        }
        Ok(Self {
            nodes: builder.nodes,
            ranges: Vec::new(),
            order,
        })
    }

    pub fn nodes(&self) -> Vec<f32> {
        sections::local_nodes(&self.nodes, &self.ranges)
    }
    pub fn order(&self) -> Vec<u32> {
        self.order.clone()
    }

    /// Reuse the topology and its face order as objects move or deform.
    pub fn refit(&mut self, rows: &[f32]) -> Result<Vec<f32>, String> {
        if rows.len() != self.order.len() * STRIDE {
            return Err("Ray hierarchy size changed during refit".into());
        }
        for base in (0..self.nodes.len()).step_by(NODE).rev() {
            let count = self.nodes[base + 7];
            let mut bounds = Bounds::EMPTY;
            if count < 0. {
                for child in [base + NODE, (-count) as usize * NODE] {
                    bounds.include(Bounds {
                        lo: Vec3::from_slice(&self.nodes[child..]),
                        hi: Vec3::from_slice(&self.nodes[child + 4..]),
                    });
                }
            } else {
                let first = self.nodes[base + 3] as usize;
                for &i in &self.order[first..first + count as usize] {
                    bounds.include(Bounds::from_row(&rows[i as usize * STRIDE..]));
                }
            }
            bounds.lo.write_to_slice(&mut self.nodes[base..]);
            bounds.hi.write_to_slice(&mut self.nodes[base + 4..]);
        }
        Ok(self.nodes())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn faces(origins: &[f32]) -> Vec<f32> {
        let mut rows = vec![0.; origins.len() * STRIDE];
        for (row, &x) in rows.chunks_exact_mut(STRIDE).zip(origins) {
            row[0] = x;
            row[4] = x + 1.;
            row[8] = x;
            row[9] = 1.;
        }
        rows
    }

    #[test]
    fn visits_near_bounds_first_and_keeps_leaf_order_during_refit() {
        let rows = faces(&[0., 1., 100., 101.]);
        let mut tree = RayHierarchy::new(&rows, 1, &[120., 0., 0.]).unwrap();
        let order = tree.order();
        assert_eq!(order, [3, 2, 1, 0]);
        let nodes = tree.refit(&faces(&[-50., 1., 33., 34.])).unwrap();
        assert_eq!(tree.order(), order);
        assert_eq!(nodes[0], -50.);
        assert_eq!(nodes[4], 35.);
        assert_eq!(nodes[3] as usize * NODE, nodes.len());
        assert_eq!(nodes[NODE], 33.);
        assert_eq!(nodes[(-nodes[7]) as usize * NODE], -50.);
    }

    #[test]
    fn coincident_faces_are_all_reachable_and_invalid_inputs_fail() {
        let mut tree = RayHierarchy::new(&faces(&[1.; 37]), 4, &[]).unwrap();
        let mut covered = Vec::new();
        for node in tree.nodes.chunks_exact(NODE) {
            if node[7] > 0. {
                let start = node[3] as usize;
                covered.extend_from_slice(&tree.order[start..start + node[7] as usize]);
            }
        }
        covered.sort_unstable();
        assert_eq!(covered, (0..37).collect::<Vec<_>>());
        assert!(tree.refit(&[]).is_err());
        assert!(RayHierarchy::new(&[0.], 1, &[]).is_err());
        assert!(RayHierarchy::new(&[], 0, &[]).is_err());
        assert!(RayHierarchy::new(&[], 1, &[1., 2.]).is_err());
        assert!(RayHierarchy::new(&[], 1, &[]).unwrap().nodes().is_empty());
    }
}
