// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Choose how to evaluate a derivative at a fixed point. The caller admits
//! implementations against the same primal, domain and arithmetic contract.
//! One forward sweep pushes one input seed, one reverse sweep pulls one
//! output seed. Compression changes the number of required directions.

pub mod jacobian;

/// The requested quantity is independent of the implementation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Product {
    /// J times one input direction.
    Jvp,
    /// J transposed times one output cotangent. Includes a scalar gradient.
    Vjp,
    /// All entries, including any recovery from a compressed representation.
    Jacobian,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Direction {
    Forward,
    Reverse,
}

/// Cost units must be the same for both candidates. For a measured whole
/// invocation set `fixed` to elapsed nanoseconds and `per_sweep` to zero.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Estimate {
    /// Primal, tape construction, recovery, transfer and launch costs
    /// charged once. A fused evaluation may include these in the sweep.
    pub fixed: u64,
    pub per_sweep: u64,
    /// Peak live storage including retained values and any seed batches.
    pub peak_bytes: u64,
}

/// The target may supply either, both, or neither of the legal variants.
/// Unavailable variants never participate in cost comparisons.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Candidates {
    pub forward: Option<Estimate>,
    pub reverse: Option<Estimate>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Plan {
    pub direction: Direction,
    pub sweeps: u64,
    pub cost: u128,
    pub peak_bytes: u64,
}

impl Candidates {
    /// Counts are the independent directions needed for all columns/rows,
    /// after structural elimination, coloring or batching. A zero count
    /// cannot stand in for a free implementation. Remove constant products
    /// before scheduling them.
    pub fn select(
        self,
        product: Product,
        columns: u64,
        rows: u64,
        memory_limit: u64,
        force: Option<Direction>,
    ) -> Option<Plan> {
        let variants = [
            (Direction::Forward, self.forward, columns, Product::Jvp),
            (Direction::Reverse, self.reverse, rows, Product::Vjp),
        ];
        variants
            .into_iter()
            .filter_map(|(direction, estimate, count, native)| {
                let estimate = estimate?;
                if force.is_some_and(|d| d != direction) || estimate.peak_bytes > memory_limit {
                    return None;
                }
                let sweeps = if native == product { 1 } else { count };
                (sweeps != 0).then_some(Plan {
                    direction,
                    sweeps,
                    cost: u128::from(estimate.fixed)
                        + u128::from(estimate.per_sweep) * u128::from(sweeps),
                    peak_bytes: estimate.peak_bytes,
                })
            })
            .min_by_key(|plan| {
                // Break equal costs and storage in favor of a direct product.
                let prefer = match product {
                    Product::Vjp => Direction::Reverse,
                    Product::Jvp | Product::Jacobian => Direction::Forward,
                };
                (plan.cost, plan.peak_bytes, plan.direction != prefer)
            })
    }
}

#[cfg(test)]
mod tests {
    use super::{Candidates, Direction::*, Estimate, Product::*};

    fn choices() -> Candidates {
        let estimate = Estimate {
            fixed: 0,
            per_sweep: 1,
            peak_bytes: 8,
        };
        Candidates {
            forward: Some(estimate),
            reverse: Some(estimate),
        }
    }

    #[test]
    fn a_single_product_is_not_a_dense_jacobian() {
        let select = |product, n, m| choices().select(product, n, m, 8, None).unwrap();
        assert_eq!(select(Jacobian, 2, 100).direction, Forward);
        assert_eq!(select(Jacobian, 100, 2).direction, Reverse);
        assert_eq!(select(Vjp, 2, 100).direction, Reverse);
        assert_eq!(select(Vjp, 1856, 1).sweeps, 1);
        assert_eq!(select(Jvp, 100, 2).direction, Forward);
        assert_eq!(select(Jvp, 1, 1).direction, Forward);
        assert_eq!(select(Vjp, 1, 1).direction, Reverse);
    }

    #[test]
    fn time_and_memory_can_overrule_dimension() {
        let mut set = choices();
        set.reverse = Some(Estimate {
            fixed: 8,
            per_sweep: 2,
            peak_bytes: 12,
        });
        let select = |n, budget, force| set.select(Vjp, n, 1, budget, force);
        assert_eq!(select(5, 12, None).unwrap().direction, Forward);
        assert_eq!(select(11, 12, None).unwrap().direction, Reverse);
        assert_eq!(select(11, 11, None).unwrap().direction, Forward);
        assert_eq!(select(5, 12, Some(Reverse)).unwrap().cost, 10);
        assert_eq!(select(5, 11, Some(Reverse)), None);
        assert_eq!(select(5, 7, None), None);
        assert_eq!(select(0, 12, Some(Forward)), None);
        set.reverse = None;
        assert_eq!(set.select(Vjp, 1, 1, 12, Some(Reverse)), None);
    }

    #[test]
    fn a_large_cost_never_wraps_to_win_the_search() {
        let mut set = choices();
        set.forward = Some(Estimate {
            fixed: u64::MAX,
            per_sweep: u64::MAX,
            peak_bytes: 0,
        });
        let best = set.select(Jacobian, u64::MAX, 100, 8, None).unwrap();
        assert_eq!(best.direction, Reverse);
        assert_eq!(best.cost, 100);
    }
}
