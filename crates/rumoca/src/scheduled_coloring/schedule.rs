// SPDX-License-Identifier: Apache-2.0
//! A narrow admission rule for linear seed sums. No runtime data are
//! inspected. The bound includes doubling a register at every addition.
//! Zero seeds therefore yield exactly +0 and all binary seed responses
//! are exact nonnegative integers in binary32 and binary64. Disjoint
//! structural row ownership means a grouped response equals the response
//! to that row's unique contributing seed, in the original operand order.

use super::{BinaryOp, ForwardRecovery, LinearOp, Placement, ScalarProgramBlock};
use rumoca_phase_schedule::{
    differentiation::jacobian::{Decision, Problem, Strategy, Trial},
    embedded::Limits,
};
use sha2::{Digest, Sha256};

impl ForwardRecovery<'_> {
    /// Bind measurements to the exact source, partition and placement. The
    /// caller pins the build, arithmetic and target in the profile digest.
    pub fn problem(&self, profile: [u8; 32]) -> Result<Problem, String> {
        let source = self.source();
        if profile == [0; 32]
            || !source.programs().iter().all(|body| {
                body.len() <= 24
                    && body.iter().all(|op| {
                        matches!(
                            op,
                            LinearOp::LoadSeed { .. }
                                | LinearOp::StoreOutput { .. }
                                | LinearOp::Binary {
                                    op: BinaryOp::Add,
                                    ..
                                }
                        )
                    })
            })
        {
            return Err("expected a pinned profile and bounded additive seed rows".into());
        }
        let rows = self.owner().pattern().rows();
        let columns = self.owner().pattern().columns();
        let mut hash = Sha256::new();
        hash.update(b"rumoca.seed-sums.v1");
        hash.update(profile);
        hash.update(
            serde_json::to_vec(&(source, rows, columns, self.groups()))
                .map_err(|e| e.to_string())?,
        );
        for p in self.scatter() {
            for v in [p.color, p.row, p.column] {
                hash.update(v.to_le_bytes());
            }
        }
        Ok(Problem {
            identity: hash.finalize().into(),
            rows,
            columns,
            colors: self.is_compressed().then(|| self.sweeps()),
        })
    }

    /// Admit only available forward implementations. Row coloring and
    /// retained Jacobians require their own producer and lifetime witnesses.
    pub fn select(
        &self,
        profile: [u8; 32],
        trials: &[Trial],
        limits: Limits,
    ) -> Result<Decision, String> {
        if trials
            .iter()
            .any(|t| !matches!(t.strategy, Strategy::Basis | Strategy::ColumnColors))
        {
            return Err("no reverse or retained producer for this scalar JVP".into());
        }
        let problem = self.problem(profile)?;
        let (rows, columns) = (u64::from(problem.rows), u64::from(problem.columns));
        // The dense result is distinct from both live work vectors. Any
        // evaluator storage and allocator overhead are additional obligations.
        let work = (rows + columns) * 8;
        let result = rows * columns * 8;
        if trials.iter().any(|t| {
            t.footprint.scratch < work
                || t.footprint
                    .nonstack_ram
                    .checked_sub(t.footprint.scratch)
                    .is_none_or(|rest| rest < result)
        }) {
            return Err("trial omits live f64 seed, response or result storage".into());
        }
        problem.select(trials, limits)
    }

    /// Replay against separately pinned trials and limits before binding
    /// the selected implementation to this immutable program owner.
    pub fn replay(
        &self,
        profile: [u8; 32],
        trials: &[Trial],
        limits: Limits,
        receipt: &Decision,
    ) -> Result<ForwardRun<'_>, String> {
        if self.select(profile, trials, limits)? != *receipt {
            return Err("Jacobian decision or evidence changed".into());
        }
        self.candidate(profile, receipt.strategy)
    }

    /// Materialize an admitted implementation for measurement. Sorting the
    /// immutable scatter once permits linear recovery on every invocation.
    pub fn candidate(
        &self,
        profile: [u8; 32],
        strategy: Strategy,
    ) -> Result<ForwardRun<'_>, String> {
        let problem = self.problem(profile)?;
        let groups = match strategy {
            Strategy::Basis => None,
            Strategy::ColumnColors if problem.colors.is_some() => Some(self.groups()),
            _ => return Err("strategy unavailable for this derivative".into()),
        };
        let mut scatter = groups.map_or_else(Vec::new, |_| self.scatter().to_vec());
        scatter.sort_unstable_by_key(|p| p.color);
        Ok(ForwardRun {
            source: self.source(),
            problem,
            groups,
            scatter,
        })
    }
}

/// Host execution of the selected forward schedule. The evaluator must
/// implement the supplied Solve source, with no externally visible effect.
/// Its first error propagates and no partial matrix is returned. The dense
/// result, seed, response and evaluator allocations belong in the measurement.
pub struct ForwardRun<'a> {
    source: &'a ScalarProgramBlock,
    problem: Problem,
    groups: Option<&'a [Box<[u32]>]>,
    scatter: Vec<Placement>,
}

impl ForwardRun<'_> {
    pub fn evaluate<E>(
        &self,
        mut sweep: impl FnMut(&ScalarProgramBlock, &[f64], &mut [f64]) -> Result<(), E>,
    ) -> Result<Vec<f64>, E> {
        let m = self.problem.rows as usize;
        let n = self.problem.columns as usize;
        let mut seed = vec![0.; n];
        let mut values = vec![0.; m];
        let mut result = vec![0.; m * n];
        if let Some(groups) = self.groups {
            let mut remaining = self.scatter.as_slice();
            for (color, group) in groups.iter().enumerate() {
                for &col in group {
                    seed[col as usize] = 1.;
                }
                sweep(self.source, &seed, &mut values)?;
                let count = remaining.partition_point(|p| p.color as usize == color);
                let (here, next) = remaining.split_at(count);
                for p in here {
                    result[p.row as usize * n + p.column as usize] = values[p.row as usize];
                }
                remaining = next;
                for &col in group {
                    seed[col as usize] = 0.;
                }
            }
        } else {
            for col in 0..n {
                seed[col] = 1.;
                sweep(self.source, &seed, &mut values)?;
                for (row, &value) in values.iter().enumerate() {
                    result[row * n + col] = value;
                }
                seed[col] = 0.;
            }
        }
        Ok(result)
    }
}
