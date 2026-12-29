// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Order-preserving column sets for a symmetric product. Only a complete
//! warp's union is pruned. A dense root row keeps its entire panel dense.

use minijinja::{Error, ErrorKind, Value};
use rumoca_ir_solve::{AncestryElimination, CompactPatternLayout};
use serde::Serialize;

const WARP: usize = 32;

#[derive(Debug, Serialize)]
struct Panel {
    /// Bit j is set if any row in this panel can read column j.
    columns: u64,
    /// Cache a complete final panel only if its supported rectangle
    /// occupies fewer cells than the corresponding packed rows.
    compact_width: Option<usize>,
    /// The producer checks that every traversed body fits this envelope.
    bodies: u32,
}

// Modelica body 1 is the base with several coordinates. Each later body
// adds one joint and refers to an earlier, one-based body. Reuse Solve's
// closure checker before allowing any omission in the CUDA deployment.
fn pattern(base: usize, parents: &[usize], roots: usize) -> Option<AncestryElimination> {
    if base == 0 || base > WARP || parents.len() > WARP || parents.first() != Some(&0) {
        return None;
    }
    let free = roots.checked_sub(1)?;
    if parents.len().checked_add(free)? > WARP
        || base * roots + parents.len() - 1 > u64::BITS as usize
    {
        return None;
    }
    let mut offsets = vec![0];
    let mut columns = Vec::new();
    for i in 0..base {
        columns.extend(0..=i);
        offsets.push(columns.len());
    }
    for (body, &parent) in parents.iter().enumerate().skip(1) {
        if parent == 0 || parent > body {
            return None;
        }
        let row = base + parent - 2;
        columns.extend_from_within(offsets[row]..offsets[row + 1]);
        columns.push(base + body - 1);
        offsets.push(columns.len());
    }
    // Each additional floating body contributes a disjoint block to the
    // unconstrained mass matrix. Contacts couple these blocks later.
    for _ in 0..free {
        let first = offsets.len() - 1;
        for axis in first..first + base {
            columns.extend(first..=axis);
            offsets.push(columns.len());
        }
    }
    AncestryElimination::from_packed(CompactPatternLayout::packed_square(
        offsets.into_boxed_slice(),
        columns.into_boxed_slice(),
    )?)
}

fn panels(base: usize, parents: &[usize], roots: usize) -> Option<Vec<Panel>> {
    let ancestry = pattern(base, parents, roots)?;
    let lower = ancestry.layout();
    let n = lower.rows();
    let mut unions = vec![0_u64; n.div_ceil(WARP)];
    for row in 0..n {
        for &col in lower.row(row).1 {
            unions[row / WARP] |= 1 << col;
            unions[col / WARP] |= 1 << row;
        }
    }
    Some(
        unions
            .into_iter()
            .enumerate()
            .map(|(index, columns)| Panel {
                columns,
                compact_width: compact_width(n, index * WARP, columns),
                // Only articulated bodies participate in the parent walk.
                bodies: ((columns >> (base - 1)) & ((1u64 << parents.len()) - 1)) as u32,
            })
            .collect(),
    )
}

fn compact_width(side: usize, start: usize, columns: u64) -> Option<usize> {
    if start != WARP || !(WARP + 1..=2 * WARP).contains(&side) {
        return None;
    }
    let rows = side - start;
    let width = columns.count_ones() as usize;
    let packed = rows * (start + side + 1) / 2;
    // The diagonal implies all trailing columns. Restoring the triangle
    // uses them as a consecutive suffix in increasing column order.
    let suffix = u64::MAX >> (u64::BITS as usize - rows);
    (columns >> start == suffix && rows * width < packed).then_some(width)
}

pub(crate) fn mass_panels(
    side: usize,
    base: usize,
    roots: usize,
    values: Vec<String>,
) -> Result<Value, Error> {
    let invalid = || {
        Error::new(
            ErrorKind::InvalidOperation,
            "expected an ordered body tree with one joint per child and matching floating bases",
        )
    };
    if values.len() > WARP
        || base
            .checked_mul(roots)
            .and_then(|n| n.checked_add(values.len()))
            .and_then(|n| n.checked_sub(1))
            != Some(side)
    {
        return Err(invalid());
    }
    // Starts in the typed template view are canonical real literals.
    let parents = values
        .iter()
        .map(|x| {
            x.parse::<f64>()
                .ok()
                .filter(|v| (0.0..=32.0).contains(v) && v.fract() == 0.0)
                .map(|v| v as usize)
                .ok_or_else(invalid)
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(Value::from_serialize(
        panels(base, &parents, roots).ok_or_else(invalid)?,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sparse_warp_omits_siblings_but_keeps_ancestors_and_descendants() {
        // 26 hinges descend from the base. Three more descend from two
        // different branches, with a grandchild on the first branch.
        let mut parents = vec![1; 27];
        parents[0] = 0;
        parents.extend([2, 4, 28]);
        let p = panels(6, &parents, 1).unwrap();
        assert_eq!(p.len(), 2);
        assert_eq!(p[0].columns, (1 << 35) - 1);
        assert_eq!(p[1].columns, 63 | (1 << 6) | (1 << 8) | (7 << 32));
        assert_eq!(p[1].compact_width, Some(11));
        assert_eq!(p[1].bodies, 1 | 2 | 8 | (7 << 27));
    }

    #[test]
    fn compact_cache_owns_the_complete_trailing_triangle() {
        for side in 33..=41 {
            let rows = side - WARP;
            let diagonal = ((1u64 << rows) - 1) << WARP;
            for leading in 0..=WARP {
                let columns = diagonal | ((1u64 << leading) - 1);
                let packed = (WARP + 1..=side).sum::<usize>();
                let expected = (rows * (leading + rows) < packed).then_some(leading + rows);
                assert_eq!(compact_width(side, WARP, columns), expected);
                assert_eq!(compact_width(side, WARP, columns ^ (1 << WARP)), None);
            }
        }
    }

    #[test]
    fn panel_union_matches_independent_parent_walks() {
        for base in [1, 2, 6, 31, 32] {
            for count in 1..=WARP {
                check_parent_walk(base, count);
            }
        }
    }

    fn check_parent_walk(base: usize, count: usize) {
        let mut parents = vec![0];
        parents.extend((1..count).map(|i| 1 + (i / 2 + 3) % i));
        let masks = panels(base, &parents, 1).unwrap();
        let mut expected = vec![0_u64; (base + count - 1).div_ceil(WARP)];
        for i in 0..base + count - 1 {
            let mut body = (i + 1).saturating_sub(base);
            while body > 0 {
                let j = base + body - 1;
                expected[i / WARP] |= 1 << j;
                expected[j / WARP] |= 1 << i;
                body = parents[body] - 1;
            }
            for j in 0..base {
                expected[i / WARP] |= 1 << j;
                expected[j / WARP] |= 1 << i;
            }
        }
        assert_eq!(
            masks.iter().map(|p| p.columns).collect::<Vec<_>>(),
            expected
        );
    }

    #[test]
    fn full_chain_keeps_every_column() {
        for n in 1..=32 {
            let parents: Vec<_> = (0..n).collect();
            let p = panels(6, &parents, 1).unwrap();
            assert!(p.iter().all(|panel| panel.columns == (1 << (5 + n)) - 1));
        }
    }

    fn block_diagonal_masks(tree: usize) -> Vec<u64> {
        let mut expected = vec![0u64; (tree + 6).div_ceil(WARP)];
        for block in [0..tree, tree..tree + 6] {
            let bits = block.clone().fold(0, |mask, col| mask | (1 << col));
            for row in block {
                expected[row / WARP] |= bits;
            }
        }
        expected
    }

    #[test]
    fn extra_floating_block_has_no_tree_cross_terms() {
        for count in 1..=31 {
            let parents: Vec<_> = (0..count).collect();
            let masks = panels(6, &parents, 2).unwrap();
            let tree = count + 5;
            assert_eq!(
                masks.iter().map(|m| m.columns).collect::<Vec<_>>(),
                block_diagonal_masks(tree)
            );
        }
        assert!(panels(6, &[0], 0).is_none());
        assert!(panels(32, &[0, 1], 2).is_none());
        assert!(panels(6, &(0..32).collect::<Vec<_>>(), 2).is_none());
        assert!(mass_panels(7, 6, 2, vec!["0".into(), "1".into()]).is_err());
        assert!(mass_panels(13, 6, 2, vec!["0".into(), "1".into()]).is_ok());
    }

    #[test]
    fn malformed_or_ambiguous_trees_never_authorize_pruning() {
        for parents in [&[][..], &[1], &[0, 0], &[0, 2], &[0, 1, 5], &[0; 33]] {
            assert!(panels(6, parents, 1).is_none());
        }
        assert!(mass_panels(7, 6, 1, vec!["0".into(), "1.5".into()]).is_err());
        assert!(mass_panels(8, 6, 1, vec!["0".into(), "1".into()]).is_err());
    }
}
