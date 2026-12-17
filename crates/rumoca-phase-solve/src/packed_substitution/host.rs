//! Compact host rendering data selected from a verified substitution.

use rumoca_ir_solve::{MAX_UNROLLED_OPERATIONS, SolveDeviceArithmetic, SolveTargetProfile};
use serde::Serialize;

use super::PackedSubstitution;

#[derive(Debug, Serialize)]
pub struct PackedSubstitutionHostPlan {
    rows: Vec<Row>,
}

#[derive(Debug, Serialize)]
struct Row {
    index: usize,
    terms: Vec<Product>,
    first_lanes: [Option<Product>; 4],
    next_groups: Vec<[Product; 4]>,
    tail: Vec<Product>,
}

#[derive(Clone, Copy, Debug, Serialize)]
struct Product {
    factor: usize,
    column: usize,
}

impl PackedSubstitution<'_, '_> {
    /// Select the native Binary64 spelling for a portable host target.
    pub fn host_plan(&self, target: &SolveTargetProfile) -> Option<PackedSubstitutionHostPlan> {
        let layout = self.layout();
        // Each entry needs at most a product and a sum in both sweeps.
        // The row allowance covers its test, scale and lane reduction.
        if target.device_arithmetic() != SolveDeviceArithmetic::Portable
            || 4 * layout.len() + 8 * layout.rows() > MAX_UNROLLED_OPERATIONS
        {
            return None;
        }
        let rows = (0..layout.rows())
            .map(|index| {
                let (entries, columns) = layout.row(index);
                let terms = entries
                    .zip(columns)
                    .take(columns.len() - 1)
                    .map(|(factor, &column)| Product { factor, column })
                    .collect::<Vec<_>>();
                let mut groups = terms.chunks_exact(4);
                let first_lanes = groups.next().map_or([None; 4], |first| {
                    std::array::from_fn(|lane| Some(first[lane]))
                });
                let next_groups = groups
                    .by_ref()
                    .map(|group| std::array::from_fn(|lane| group[lane]))
                    .collect();
                let tail = groups.remainder().to_vec();
                Row {
                    index,
                    terms,
                    first_lanes,
                    next_groups,
                    tail,
                }
            })
            .collect();
        Some(PackedSubstitutionHostPlan { rows })
    }
}
