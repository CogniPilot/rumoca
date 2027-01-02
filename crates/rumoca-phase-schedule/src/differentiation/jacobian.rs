// SPDX-License-Identifier: Apache-2.0
//! Whole-Jacobian alternatives for a single measured region. The admitting
//! caller owns the checked seed partition, numerical equivalence and target
//! identity. A price covers the entire invocation, including setup, calls,
//! seed materialization, recovery, retained data and any final copies.

use crate::{embedded, layout, measured};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Strategy {
    Basis,
    ColumnColors,
    ReverseBasis,
    RetainedJacobian,
}

/// A target and workload specific observation. The identity binds the exact
/// source, output contract, arithmetic, layout, target and build. A missing
/// row is unavailable. Never substitute timing for a different shape.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Trial {
    pub identity: [u8; 32],
    pub strategy: Strategy,
    pub elapsed_ns: Vec<u64>,
    pub footprint: embedded::Footprint,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Problem {
    pub identity: [u8; 32],
    pub rows: u32,
    pub columns: u32,
    /// None unless the caller has admitted grouped forward evaluation.
    pub colors: Option<u32>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Decision {
    pub strategy: Strategy,
    pub sweeps: u32,
    /// Price, resource feasibility and exact linked alternative index.
    pub search: measured::Decision,
    pub limits: embedded::Limits,
    pub problem: Problem,
    pub trials: Vec<Trial>,
}

impl Problem {
    /// Only entries already shown interchangeable may be passed. Sweep
    /// counts explain the work and never multiply an inclusive measurement.
    pub fn select(self, trials: &[Trial], limits: embedded::Limits) -> Result<Decision, String> {
        if self.identity == [0; 32]
            || self.rows == 0
            || self.columns == 0
            || self.colors.is_some_and(|c| c == 0 || c >= self.columns)
        {
            return Err("invalid Jacobian dimensions, identity or coloring".into());
        }
        if trials.is_empty() || trials.len() > 4 {
            return Err("expected one measured row per available Jacobian strategy".into());
        }
        // Prefer uncompressed forward on equal prices, independent of the
        // order of measurements. The receipt still indexes the original rows.
        let mut order: Vec<_> = (0..trials.len()).collect();
        order.sort_unstable_by_key(|&i| trials[i].strategy);
        let mut variants = Vec::new();
        let mut linked = Vec::new();
        let mut sweeps = Vec::new();
        for (position, &i) in order.iter().enumerate() {
            let t = &trials[i];
            if t.identity != self.identity || trials[..i].iter().any(|v| v.strategy == t.strategy) {
                return Err(format!("stale or duplicate Jacobian trial {i}"));
            }
            sweeps.push(match t.strategy {
                Strategy::Basis => self.columns,
                Strategy::ColumnColors => self.colors.ok_or("missing checked column groups")?,
                Strategy::ReverseBasis => self.rows,
                Strategy::RetainedJacobian => 0,
            });
            variants.push(layout::Variant {
                inputs: Vec::new(),
                output: 0,
                duration_ns: measured::measured_ns(&t.elapsed_ns)?,
                conversions: Default::default(),
            });
            linked.push(measured::Linked {
                choices: vec![position],
                footprint: t.footprint,
            });
        }
        let graph = [layout::Region {
            inputs: Vec::new(),
            variants,
        }];
        // At most four local transitions and four linked assignment checks.
        let mut search = measured::choose(&graph, 16, limits, &linked)?;
        let position = search.choices[0];
        let index = order[position];
        search.choices[0] = index;
        Ok(Decision {
            strategy: trials[index].strategy,
            sweeps: sweeps[position],
            search,
            limits,
            problem: self,
            trials: trials.to_vec(),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use embedded::{Footprint, Limits};

    #[test]
    fn every_admitted_route_can_win_and_matches_the_feasible_minimum() {
        let problem = Problem {
            identity: [1; 32],
            rows: 5,
            columns: 10,
            colors: Some(3),
        };
        let limits = Limits {
            flash: 100,
            ram: 30,
            scratch: 10,
            stack: 10,
        };
        let strategies = [
            Strategy::Basis,
            Strategy::ColumnColors,
            Strategy::ReverseBasis,
            Strategy::RetainedJacobian,
        ];
        for permutation in 0..64 {
            let fastest = permutation / 16;
            let allowed = permutation % 16;
            let mut rows = Vec::new();
            for (i, strategy) in strategies.into_iter().enumerate() {
                rows.push(Trial {
                    identity: problem.identity,
                    strategy,
                    elapsed_ns: vec![1 + ((i + 4 - fastest) % 4) as u64],
                    footprint: Footprint {
                        flash: 100 + u64::from(allowed & (1 << i) == 0),
                        nonstack_ram: 20,
                        scratch: 10,
                        stack_bound: Some(10),
                    },
                });
            }
            let expected = (0..4)
                .filter(|i| allowed & (1 << i) != 0)
                .min_by_key(|i| rows[*i].elapsed_ns[0]);
            let selected = problem.select(&rows, limits);
            assert_eq!(
                selected.as_ref().ok().map(|s| s.search.choices[0]),
                expected
            );
            if let Some(i) = expected {
                assert_eq!(selected.unwrap().sweeps, [10, 3, 5, 0][i]);
            }
        }
    }
}
