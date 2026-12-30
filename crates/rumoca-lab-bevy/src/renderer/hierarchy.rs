//! A threaded BVH. A miss skips to the first node after the current subtree.
//! Mesh nodes use local coordinates, instance nodes use world coordinates.
use bevy::prelude::*;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) struct Bounds {
    pub min: Vec3,
    pub max: Vec3,
}

impl Bounds {
    pub fn union(self, b: Self) -> Self {
        Self {
            min: self.min.min(b.min),
            max: self.max.max(b.max),
        }
    }

    pub fn transformed(self, transform: Mat4) -> Self {
        let center = transform.transform_point3((self.min + self.max) * 0.5);
        let half = (self.max - self.min) * 0.5;
        let radius = (transform.x_axis.abs() * half.x
            + transform.y_axis.abs() * half.y
            + transform.z_axis.abs() * half.z)
            .truncate();
        Self {
            min: center - radius,
            max: center + radius,
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
pub(super) struct Item<T> {
    pub bounds: Bounds,
    pub value: T,
}

pub(super) type Node = [[u32; 4]; 2];

fn row(point: Vec3, index: u32) -> [u32; 4] {
    [
        point.x.to_bits(),
        point.y.to_bits(),
        point.z.to_bits(),
        index,
    ]
}

pub(super) fn append<T>(
    items: &mut [Item<T>],
    first: u32,
    nodes: &mut Vec<Node>,
) -> Option<Bounds> {
    append_at(items, first, nodes, 0)
}

/// Build into a scratch buffer whose first node will land at `offset` in the shared tree.
pub(super) fn append_at<T>(
    items: &mut [Item<T>],
    first: u32,
    nodes: &mut Vec<Node>,
    offset: u32,
) -> Option<Bounds> {
    let bounds = items.iter().map(|v| v.bounds).reduce(Bounds::union)?;
    let index = nodes.len();
    nodes.push(Node::default());
    let count = if items.len() > 4 {
        let size = bounds.max - bounds.min;
        let axis = size.max_position();
        let mid = items.len() / 2;
        let key = |v: &Item<T>| v.bounds.min[axis] + v.bounds.max[axis];
        items.select_nth_unstable_by(mid, |a, b| key(a).total_cmp(&key(b)));
        let (left, right) = items.split_at_mut(mid);
        append_at(left, first, nodes, offset);
        append_at(right, first + mid as u32, nodes, offset);
        0
    } else {
        items.len() as u32
    };
    let step = (offset + nodes.len() as u32) << 4 | count;
    nodes[index] = [row(bounds.min, step), row(bounds.max, first)];
    Some(bounds)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn subtrees_skip_to_sibling_or_end_and_cover_each_primitive_once() {
        let mut nodes = vec![Node::default()];
        let mut items: Vec<_> = (0..45)
            .rev()
            .map(|i| Item {
                bounds: Bounds {
                    min: Vec3::X * i as f32,
                    max: Vec3::X * i as f32 + Vec3::ONE,
                },
                value: i,
            })
            .collect();
        let bounds = append(&mut items, 9, &mut nodes).unwrap();
        assert_eq!(bounds.max, Vec3::new(45.0, 1.0, 1.0));
        assert_eq!((nodes[1][0][3] >> 4) as usize, nodes.len());
        let mut next = 9;
        for (i, [low, high]) in nodes.iter().enumerate().skip(1) {
            let end = (low[3] >> 4) as usize;
            assert!((i + 1..=nodes.len()).contains(&end));
            if low[3] & 15 == 0 {
                let sibling = (nodes[i + 1][0][3] >> 4) as usize;
                assert_eq!((nodes[sibling][0][3] >> 4) as usize, end);
            } else {
                assert_eq!(high[3], next);
                next += low[3] & 15;
            }
        }
        assert_eq!(next, 54);
    }

    #[test]
    fn affine_box_contains_mirrored_rotated_corners() {
        let bounds = Bounds {
            min: Vec3::ZERO,
            max: Vec3::ONE,
        };
        let m = Mat4::from_scale_rotation_translation(
            Vec3::new(-2., 1., 3.),
            Quat::from_rotation_y(0.7),
            Vec3::Z,
        );
        let world = bounds.transformed(m);
        for i in 0..8 {
            let p = m.transform_point3(Vec3::new(
                (i & 1) as f32,
                ((i >> 1) & 1) as f32,
                (i >> 2) as f32,
            ));
            assert!(p.cmpge(world.min - 0.0001).all() && p.cmple(world.max + 0.0001).all());
        }
    }
}
