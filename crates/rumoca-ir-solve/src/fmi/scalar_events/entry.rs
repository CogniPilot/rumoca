//! Event-entry snapshots and iteration history copy runs.

use std::collections::BTreeMap;

use serde::Serialize;

use super::PreLane;

#[derive(Debug, Serialize)]
pub(super) struct CopyRun {
    column: &'static str,
    source: usize,
    target: usize,
    count: usize,
}

fn append(runs: &mut Vec<CopyRun>, column: &'static str, source: usize, target: usize) {
    if let Some(run) = runs.last_mut()
        && run.column == column
        && run.source.checked_add(run.count) == Some(source)
        && run.target.checked_add(run.count) == Some(target)
    {
        run.count += 1;
    } else {
        runs.push(CopyRun {
            column,
            source,
            target,
            count: 1,
        });
    }
}

/// Coalesce lanes in the issued iteration order. A run never crosses a
/// storage column or a gap in either the source or the destination.
pub(super) fn iteration_runs(pre: &[PreLane], lanes: &[usize]) -> Vec<CopyRun> {
    let mut runs = Vec::new();
    for &index in lanes {
        let lane = &pre[index];
        append(&mut runs, lane.column, lane.source, lane.dest);
    }
    runs
}

#[derive(Debug, Serialize)]
pub(super) struct EventEntryStorage {
    full_parameters: bool,
    scalar_count: usize,
    capture: Vec<CopyRun>,
    seed_history: Vec<CopyRun>,
    condition_sources: Vec<usize>,
}

impl EventEntryStorage {
    pub(super) fn new(pre: &[PreLane], conditions: &[usize], full_parameters: bool) -> Self {
        let mut slots = BTreeMap::new();
        for lane in pre {
            if lane.column == "y" || !full_parameters {
                slots.insert((lane.column, lane.source), 0);
            }
        }
        if !full_parameters {
            slots.extend(conditions.iter().map(|&index| (("p", index), 0)));
        }
        let mut capture = Vec::new();
        for (offset, (&(column, index), slot)) in slots.iter_mut().enumerate() {
            *slot = offset;
            append(&mut capture, column, index, offset);
        }

        // Read the saved values in binding order, including when destinations
        // overlap sources in the live parameter array.
        let mut seed_history = Vec::new();
        for lane in pre {
            let (column, source) = if lane.column == "p" && full_parameters {
                ("rmc_entry_p", lane.source)
            } else {
                ("rmc_entry_values", slots[&(lane.column, lane.source)])
            };
            append(&mut seed_history, column, source, lane.dest);
        }
        let condition_sources = conditions
            .iter()
            .map(|&index| {
                if full_parameters {
                    index
                } else {
                    slots[&("p", index)]
                }
            })
            .collect();
        Self {
            full_parameters,
            scalar_count: slots.len(),
            capture,
            seed_history,
            condition_sources,
        }
    }
}

#[test]
fn event_entry_reuses_captured_values_and_seeds_history_from_its_snapshot() {
    let pre = [
        PreLane {
            dest: 2,
            column: "p",
            source: 1,
        },
        PreLane {
            dest: 1,
            column: "y",
            source: 5,
        },
        PreLane {
            dest: 0,
            column: "p",
            source: 2,
        },
        PreLane {
            dest: 3,
            column: "p",
            source: 1,
        },
        PreLane {
            dest: 4,
            column: "y",
            source: 5,
        },
    ];
    let y = [10, 11, 12, 13, 14, 15];
    let p = [20, 21, 22, 23, 24, 25];
    let conditions = [2, 5, 2];
    for full_parameters in [false, true] {
        let entry = EventEntryStorage::new(&pre, &conditions, full_parameters);
        let mut packed = vec![0; entry.scalar_count];
        assert_eq!(packed.len(), if full_parameters { 1 } else { 4 });
        for run in &entry.capture {
            let source = if run.column == "y" { &y } else { &p };
            packed[run.target..run.target + run.count]
                .copy_from_slice(&source[run.source..run.source + run.count]);
        }
        let mut live = p;
        for run in &entry.seed_history {
            let source: &[i32] = if run.column == "rmc_entry_p" {
                &p
            } else {
                &packed
            };
            live[run.target..run.target + run.count]
                .copy_from_slice(&source[run.source..run.source + run.count]);
        }
        assert_eq!(live, [22, 15, 21, 21, 15, 25]);
        let saved = if full_parameters { &p[..] } else { &packed };
        assert_eq!(
            entry
                .condition_sources
                .iter()
                .map(|&slot| saved[slot])
                .collect::<Vec<_>>(),
            vec![22, 25, 22],
        );
    }
}

#[test]
fn event_iteration_runs_keep_the_issued_lane_order() {
    let pre = [
        PreLane {
            dest: 2,
            column: "p",
            source: 0,
        },
        PreLane {
            dest: 3,
            column: "p",
            source: 1,
        },
        PreLane {
            dest: 4,
            column: "y",
            source: 2,
        },
        PreLane {
            dest: 5,
            column: "y",
            source: 3,
        },
        PreLane {
            dest: 0,
            column: "p",
            source: 2,
        },
    ];
    let runs = iteration_runs(&pre, &[4, 0, 1, 3, 2]);
    assert_eq!(
        runs.iter()
            .map(|run| (run.column, run.source, run.target, run.count))
            .collect::<Vec<_>>(),
        [
            ("p", 2, 0, 1),
            ("p", 0, 2, 2),
            ("y", 3, 5, 1),
            ("y", 2, 4, 1)
        ],
    );
}
