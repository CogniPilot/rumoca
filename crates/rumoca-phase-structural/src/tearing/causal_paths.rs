//! Structural dependence of the residuals left after exact isolation.

use super::{HashSet, TearingResult};

/// A reduced derivative sums contributions through the recovered operands
/// of its residual. If every entry needs at least two such contributions,
/// cancellation can determine the side of a switch. Prefer a plan retaining
/// a balance in the tear variables themselves. Incidence alone makes no
/// claim about the sign or magnitude of any coefficient.
pub(super) fn loses_direct_balance(
    first: &TearingResult,
    next: &TearingResult,
    rows: &[HashSet<usize>],
) -> bool {
    let tears = |plan: &TearingResult| {
        plan.tear_var_local_indices
            .iter()
            .copied()
            .collect::<HashSet<_>>()
    };
    let original = tears(first);
    if !first
        .residual_eq_local_indices
        .iter()
        .any(|&r| !rows[r].is_empty() && rows[r].is_subset(&original))
    {
        return false;
    }
    let remaining = tears(next);
    next.residual_eq_local_indices
        .iter()
        .all(|&r| rows[r].is_disjoint(&remaining))
        && all_entries_have_multiple_paths(next, rows)
}

/// Propagate one word of tear coordinates at a time, in the issued causal
/// order. Count distinct operands at the residual, so a shared upstream
/// expression read through one operand contributes just once.
fn all_entries_have_multiple_paths(plan: &TearingResult, rows: &[HashSet<usize>]) -> bool {
    let mut support = vec![0_u64; rows.len()];
    for chunk in plan.tear_var_local_indices.chunks(u64::BITS as usize) {
        support.fill(0);
        let mut all = 0;
        for (bit, &v) in chunk.iter().enumerate() {
            support[v] = 1 << bit;
            all |= support[v];
        }
        for &(row, target) in &plan.causal_sequence {
            support[target] = rows[row].iter().fold(0, |mask, &v| mask | support[v]);
        }
        for &row in &plan.residual_eq_local_indices {
            let (mut seen, mut repeated) = (0, 0);
            for &v in &rows[row] {
                repeated |= seen & support[v];
                seen |= support[v];
            }
            if repeated != all {
                return false;
            }
        }
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_residual_needs_two_distinct_operands_for_every_tear() {
        let width = u64::BITS as usize + 1;
        let plan = TearingResult {
            tear_var_local_indices: (0..width).collect(),
            causal_sequence: vec![(0, width), (1, width + 1)],
            residual_eq_local_indices: (2..width + 2).collect(),
        };
        let mut rows = vec![HashSet::from([width, width + 1]); width + 2];
        rows[0] = (0..=width).collect();
        rows[1] = (0..width).chain([width + 1]).collect();
        assert!(all_entries_have_multiple_paths(&plan, &rows));
        rows[1].remove(&(width - 1));
        assert!(!all_entries_have_multiple_paths(&plan, &rows));
        rows[1].insert(width - 1);
        rows[width + 1].remove(&width);
        assert!(!all_entries_have_multiple_paths(&plan, &rows));
    }
}
