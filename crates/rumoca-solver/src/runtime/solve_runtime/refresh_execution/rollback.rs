//! Failure recovery for complete causal sweeps. Implicit and staged solves
//! can also write rescue coordinates and use the full incoming vector.
use super::*;

type Sequences = (solve::RefreshSequenceId, solve::RefreshSequenceId);

#[derive(Clone, Default)]
pub(in crate::runtime::solve_runtime) struct Snapshot {
    pub(super) values: Vec<f64>,
    destinations: FxHashMap<Sequences, Option<solve::IndexIntervals>>,
}

impl Snapshot {
    pub(super) fn run_causal(
        &mut self,
        plan: &solve::RefreshPlan,
        y: &mut [f64],
        run: impl FnOnce(&mut [f64]) -> Result<(), RuntimeSolveError>,
    ) -> Result<(), RuntimeSolveError> {
        let sequences = (plan.static_causal_sequence, plan.dynamic_causal_sequence);
        let sparse = if sequences.0 == Default::default() || sequences.1 == Default::default() {
            None
        } else {
            self.destinations
                .entry(sequences)
                .or_insert_with(|| {
                    let targets = plan
                        .static_causal_rows()
                        .iter()
                        .chain(plan.dynamic_causal_rows().iter())
                        .map(|row| row.target_index());
                    sparse_targets(solve::IndexIntervals::of(targets), y.len())
                })
                .as_ref()
        };

        resize_runtime_values(&mut self.values, y.len(), 0.0, "causal refresh snapshot")?;
        copy_destinations(&mut self.values, y, sparse);
        let result = run(y);
        if result.is_err() {
            copy_destinations(y, &self.values, sparse);
        }
        result
    }
}

fn sparse_targets(targets: solve::IndexIntervals, len: usize) -> Option<solve::IndexIntervals> {
    // Avoid a scatter of small copies when the sweep writes most of y.
    let run_overhead = targets.intervals().count().saturating_mul(12);
    (targets.len().saturating_add(run_overhead) < len / 2).then_some(targets)
}

fn copy_destinations(dst: &mut [f64], src: &[f64], sparse: Option<&solve::IndexIntervals>) {
    if let Some(targets) = sparse {
        for range in targets.intervals() {
            dst[range.clone()].copy_from_slice(&src[range]);
        }
    } else {
        dst.copy_from_slice(src);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sparse_snapshot_restores_the_exact_bits_of_disjoint_target_runs() {
        let mut y = [3.0; 160];
        y[0] = -0.0;
        y[159] = f64::from_bits(0x7ff8_0000_0000_00a1);
        let original = y.map(f64::to_bits);
        let mut snapshot = [1.0; 160];
        let targets = solve::IndexIntervals::of([159, 0, 2, 1, 2, 12]);
        let sparse = sparse_targets(targets, y.len()).expect("sparse");
        copy_destinations(&mut snapshot, &y, Some(&sparse));
        assert_eq!(snapshot[5], 1.0);
        for i in sparse.iter() {
            y[i] = 4.0;
        }
        copy_destinations(&mut y, &snapshot, Some(&sparse));
        assert_eq!(original, y.map(f64::to_bits));
        assert!(sparse_targets(solve::IndexIntervals::range(0, y.len()), y.len()).is_none());
    }
}
