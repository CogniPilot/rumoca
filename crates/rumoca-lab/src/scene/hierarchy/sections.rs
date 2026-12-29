//! Expose disjoint mesh subtrees to the scene hierarchy. Large, overlapping
//! meshes (for example an entire forest) otherwise send nearly every ray
//! through long runs of empty space. No vertex or triangle is duplicated.
use super::{NODE, RayHierarchy, STRIDE, frame::world_bounds};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

const SECTION: usize = NODE + 1;
const OBJECT: usize = 48;

fn collect(
    nodes: &[f32],
    first: usize,
    end: usize,
    limit: usize,
    ranges: &mut Vec<(usize, usize)>,
) {
    if end - first <= limit {
        ranges.push((first, end));
        return;
    }
    let middle = (-nodes[first * NODE + 7]) as usize;
    collect(nodes, first + 1, middle, limit, ranges);
    collect(nodes, middle, end, limit, ranges);
}

pub(super) fn local_nodes(nodes: &[f32], ranges: &[(usize, usize)]) -> Vec<f32> {
    let mut packed = nodes.to_vec();
    for &(first, end) in ranges {
        for node in packed[first * NODE..end * NODE].chunks_exact_mut(NODE) {
            if node[7] < 0. {
                node[3] -= first as f32;
            }
        }
    }
    packed
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl RayHierarchy {
    /// Section roots in the original buffer. Stackless escape addresses in
    /// nodes() are rebased to the start of each range from this point on.
    pub fn divide(&mut self, limit: usize) -> Vec<u32> {
        self.ranges.clear();
        let count = self.nodes.len() / NODE;
        if limit > 0 && count > limit {
            collect(&self.nodes, 0, count, limit, &mut self.ranges);
        }
        self.ranges
            .iter()
            .flat_map(|&(a, b)| [a as u32, (b - a) as u32])
            .collect()
    }

    /// Local low corner, node start, high corner, node count and mesh index.
    pub fn section_bounds(rows: &[f64], sections: &[f32]) -> Result<Vec<f32>, String> {
        if !rows.len().is_multiple_of(32) || !sections.len().is_multiple_of(SECTION) {
            return Err("Invalid ray section layout".into());
        }
        let mut bounds = vec![0.; sections.len() / SECTION * STRIDE];
        let mut row = [0.; 24];
        for (section, target) in sections
            .chunks_exact(SECTION)
            .zip(bounds.chunks_exact_mut(STRIDE))
        {
            let i = section[NODE] as usize;
            if i >= rows.len() / 32 {
                return Err("Ray section references an unknown mesh".into());
            }
            row[..16].copy_from_slice(&rows[i * 32..i * 32 + 16]);
            for (dst, &value) in row[16..].iter_mut().zip(section) {
                *dst = value as f64;
            }
            world_bounds(&row, target);
        }
        Ok(bounds)
    }

    /// Gather one object record per section in traversal order. All sections of
    /// a mesh share its triangle base, camera transform and material bindings.
    pub fn arrange(&self, objects: &[f32], sections: &[f32]) -> Result<Vec<f32>, String> {
        if !objects.len().is_multiple_of(OBJECT) || sections.len() != self.order.len() * SECTION {
            return Err("Invalid ray section upload".into());
        }
        let mut out = Vec::with_capacity(self.order.len() * OBJECT);
        for &ordered in &self.order {
            let section = &sections[ordered as usize * SECTION..];
            let i = section[NODE] as usize;
            if i >= objects.len() / OBJECT {
                return Err("Ray section references an unknown object".into());
            }
            let at = out.len();
            out.extend_from_slice(&objects[i * OBJECT..(i + 1) * OBJECT]);
            out[at + 32] += section[3];
            out[at + 34] = section[7];
        }
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn section_escapes_stay_local_after_refitting_every_triangle() {
        let mut data = vec![0.; STRIDE * 37];
        for (i, row) in data.chunks_exact_mut(STRIDE).enumerate() {
            row[0] = i as f32;
            row[4] = i as f32 + 1.;
            row[8] = i as f32;
            row[9] = 1.;
        }
        let mut tree = RayHierarchy::new(&data, 2, &[]).unwrap();
        let ranges = tree.divide(8);
        assert!(ranges.len() > 2);
        for row in data.chunks_exact_mut(STRIDE) {
            row[1] -= 3.;
        }
        let nodes = tree.refit(&data).unwrap();
        let mut count = 0;
        for pair in ranges.chunks_exact(2) {
            let start = pair[0] as usize * NODE;
            let size = pair[1] as usize;
            assert_eq!(nodes[start + 1], -3.);
            for node in nodes[start..start + size * NODE].chunks_exact(NODE) {
                if node[7] > 0. {
                    count += node[7] as usize;
                } else {
                    assert!(node[3] <= size as f32);
                }
            }
        }
        assert_eq!(count, 37);
    }
}
