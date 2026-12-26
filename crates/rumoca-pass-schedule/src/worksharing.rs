// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Divide a fixed parallelism budget between independent instances.
//!
//! A caller may use this for a strided loop whose workers own disjoint
//! residue classes. The maximum is a legal upper bound on the stride, not
//! a bound on how many elements the loop visits.

/// Allocate whole groups per instance. A group may represent a scalar
/// worker, a vector of lanes, or one team working on a single item.
/// Even when instances outnumber available workers, each instance gets
/// at least one group, and runs in a later wave if necessary.
pub fn strided_width(
    instances: u32,
    limit: u32,
    group_width: u32,
    resident_groups: u64,
    waves: u32,
) -> Option<u32> {
    let groups = limit.checked_div(group_width)?;
    if groups == 0 || resident_groups == 0 || waves == 0 {
        return None;
    }
    let budget = u128::from(resident_groups) * u128::from(waves);
    let per_instance = budget.checked_div(u128::from(instances))?;
    Some(per_instance.clamp(1, u128::from(groups)) as u32 * group_width)
}

#[cfg(test)]
mod tests {
    use super::strided_width;

    #[test]
    fn invalid_or_empty_domains_have_no_launch() {
        assert_eq!(strided_width(0, 9, 1, 2, 1), None);
        assert_eq!(strided_width(4, 7, 8, 2, 1), None);
        assert_eq!(strided_width(4, 9, 0, 2, 1), None);
        assert_eq!(strided_width(4, 9, 1, 0, 1), None);
        assert_eq!(strided_width(4, 9, 1, 2, 0), None);
    }

    #[test]
    fn groups_stay_aligned_while_scaling_independent_instances() {
        assert_eq!(strided_width(4, 17, 4, 8, 2), Some(16));
        assert_eq!(strided_width(8, 17, 4, 8, 2), Some(8));
        assert_eq!(strided_width(100, 17, 4, 8, 2), Some(4));
        assert_eq!(strided_width(1, 17, 4, u64::MAX, u32::MAX), Some(16));
    }
}
