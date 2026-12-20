//! Packed parameter storage for relation/event cycle detection.
use serde::Serialize;

use super::ScalarEventRoot;
use crate::SolveProblem;

#[derive(Debug, Serialize)]
pub(super) struct SurfaceParameters {
    count: usize,
    runs: Vec<SurfaceRun>,
    root_offsets: Vec<Option<usize>>,
}

#[derive(Debug, Serialize)]
struct SurfaceRun {
    source: usize,
    packed: usize,
    count: usize,
}

impl SurfaceParameters {
    /// Parameters packed into each history snapshot.
    pub(super) fn count(&self) -> usize {
        self.count
    }

    pub(super) fn new(
        problem: &SolveProblem,
        roots: &[ScalarEventRoot],
    ) -> Result<Self, &'static str> {
        let lanes: Vec<_> = problem.event_iteration_parameters().into_iter().collect();
        if lanes
            .last()
            .is_some_and(|&last| last >= problem.layout.p_scalars())
        {
            return Err("the surface history exceeds the parameter layout");
        }
        let root_offsets = roots
            .iter()
            .map(|root| {
                root.memory
                    .map(|source| {
                        lanes
                            .binary_search(&source)
                            .map_err(|_| "the surface history omits a relation memory")
                    })
                    .transpose()
            })
            .collect::<Result<Vec<_>, _>>()?;
        let mut runs: Vec<SurfaceRun> = Vec::new();
        for (packed, &source) in lanes.iter().enumerate() {
            if let Some(run) = runs.last_mut()
                && run.source.checked_add(run.count) == Some(source)
            {
                run.count += 1;
            } else {
                runs.push(SurfaceRun {
                    source,
                    packed,
                    count: 1,
                });
            }
        }
        Ok(Self {
            count: lanes.len(),
            runs,
            root_offsets,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ScalarSlot, VarLayout};

    fn root(memory: Option<usize>) -> ScalarEventRoot {
        ScalarEventRoot {
            role: "search",
            memory,
            zero: "previous",
            algebraic_dependent: false,
        }
    }

    #[test]
    fn history_packs_only_event_writes_and_maps_relation_memory_into_it() {
        let mut problem = SolveProblem {
            layout: VarLayout::from_parts(Default::default(), 0, 1024),
            ..Default::default()
        };
        problem.events.condition_memory_parameter_indices = vec![20, 11, 12];
        problem.events.root_relation_memory_targets = vec![
            None,
            Some(ScalarSlot::P {
                index: 21,
                byte_offset: 168,
            }),
        ];
        problem.clocks.activation_parameter_indices = vec![10, 20];
        let history = SurfaceParameters::new(&problem, &[root(None), root(Some(21))]).unwrap();
        assert_eq!(history.count, 5);
        assert_eq!(
            history
                .runs
                .iter()
                .map(|run| (run.source, run.packed, run.count))
                .collect::<Vec<_>>(),
            [(10, 0, 3), (20, 3, 2)]
        );
        assert_eq!(history.root_offsets, [None, Some(4)]);
        assert!(SurfaceParameters::new(&problem, &[root(Some(19))]).is_err());
        problem.events.condition_memory_parameter_indices.push(1024);
        assert!(SurfaceParameters::new(&problem, &[]).is_err());
    }
}
