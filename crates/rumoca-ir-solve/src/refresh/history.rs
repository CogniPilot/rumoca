//! Ordered history transfers shared by event entry and event commit.
use crate::{PreParamSource, SolveLayout};

#[derive(Debug, PartialEq, Eq, serde::Serialize)]
pub(crate) struct HistoryRun {
    src: usize,
    dst: usize,
    count: usize,
    from_y: bool,
    #[serde(skip)]
    pub(crate) reusable_between_events: bool,
}

impl SolveLayout {
    pub(crate) fn history_runs(&self) -> Vec<HistoryRun> {
        let mut destinations = std::collections::BTreeSet::new();
        let mut shared_destinations = std::collections::BTreeSet::new();
        for binding in &self.pre_param_bindings {
            if !destinations.insert(binding.dest_p_index) {
                shared_destinations.insert(binding.dest_p_index);
            }
        }
        let mut runs: Vec<HistoryRun> = Vec::new();
        for binding in &self.pre_param_bindings {
            let (from_y, src) = match binding.source {
                PreParamSource::Y { index } => (true, index),
                PreParamSource::P { index } => (false, index),
            };
            let dst = binding.dest_p_index;
            // An in-place forward copy may read an earlier destination. Split
            // before that dependency so each run observes the ordered scalar semantics.
            // P sources are stable within the integrator interval unless an
            // ordered pre() transfer also owns the source or destination.
            let reusable_between_events =
                !from_y && !destinations.contains(&src) && !shared_destinations.contains(&dst);
            if let Some(run) = runs.last_mut()
                && run.from_y == from_y
                && run.reusable_between_events == reusable_between_events
                && run.dst.checked_add(run.count) == Some(dst)
                && run.src.checked_add(run.count) == Some(src)
                && (from_y || run.dst <= run.src || run.count < run.dst - run.src)
            {
                run.count += 1;
            } else {
                runs.push(HistoryRun {
                    src,
                    dst,
                    count: 1,
                    from_y,
                    reusable_between_events,
                });
            }
        }
        runs
    }
}

#[test]
fn overlapping_history_runs_replay_the_ordered_scalar_copies() {
    for src in 0..4 {
        for dst in 0..4 {
            for from_y in [false, true] {
                assert_runs_replay_scalar_copies(src, dst, from_y);
            }
        }
    }
}

#[test]
fn repeated_interval_preserves_live_and_chained_history_in_order() {
    use crate::PreParamBinding;
    let pairs = [
        (6, PreParamSource::P { index: 0 }),
        (7, PreParamSource::P { index: 1 }),
        (8, PreParamSource::Y { index: 0 }),
        (9, PreParamSource::P { index: 8 }),
        (10, PreParamSource::P { index: 2 }),
        (10, PreParamSource::Y { index: 1 }),
        (11, PreParamSource::P { index: 6 }),
    ];
    let layout = SolveLayout {
        pre_param_bindings: pairs
            .into_iter()
            .map(|(dest_p_index, source)| PreParamBinding {
                dest_p_index,
                source,
                clock_schedule: None,
            })
            .collect(),
        ..Default::default()
    };
    let runs = layout.history_runs();
    let reusable: Vec<_> = runs
        .iter()
        .filter(|run| run.reusable_between_events)
        .map(|run| (run.dst, run.count))
        .collect();
    assert_eq!(reusable, vec![(6, 2)]);
    let mut full = [0.; 12];
    full[..3].copy_from_slice(&[11., 12., 13.]);
    let mut reused = full;
    for step in 0..4 {
        let y = [step as f64, (step + 1) as f64];
        for run in &runs {
            replay_history_run(run, &y, &mut full);
            if step == 0 || !run.reusable_between_events {
                replay_history_run(run, &y, &mut reused);
            }
        }
        assert_eq!(reused, full);
    }
}

#[cfg(test)]
fn replay_history_run(run: &HistoryRun, y: &[f64], parameters: &mut [f64]) {
    for lane in 0..run.count {
        let src = run.src + lane;
        parameters[run.dst + lane] = if run.from_y { y[src] } else { parameters[src] };
    }
}

/// Four bindings from `src` to `dst`: the runs must leave what the ordered
/// scalar copies leave.
#[cfg(test)]
fn assert_runs_replay_scalar_copies(src: usize, dst: usize, from_y: bool) {
    let mut layout = SolveLayout::default();
    let y = [10, 11, 12, 13, 14, 15, 16];
    let mut expected = [0, 1, 2, 3, 4, 5, 6];
    let mut actual = expected;
    for lane in 0..4 {
        let index = src + lane;
        let source = if from_y {
            PreParamSource::Y { index }
        } else {
            PreParamSource::P { index }
        };
        layout.pre_param_bindings.push(crate::PreParamBinding {
            dest_p_index: dst + lane,
            source,
            clock_schedule: None,
        });
        expected[dst + lane] = if from_y { y[index] } else { expected[index] };
    }
    for run in layout.history_runs() {
        let range = run.src..run.src + run.count;
        if run.from_y {
            actual[run.dst..run.dst + run.count].copy_from_slice(&y[range]);
        } else {
            actual.copy_within(range, run.dst);
        }
    }
    assert_eq!(actual, expected, "src={src} dst={dst} from_y={from_y}");
}
