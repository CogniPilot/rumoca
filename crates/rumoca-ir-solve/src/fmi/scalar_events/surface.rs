//! Packed parameter storage for relation/event cycle detection.
use std::collections::BTreeSet;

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
    scope: SurfaceScope,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
enum SurfaceScope {
    Full,
    AfterClock,
    FixedPre,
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
        let after_clock = problem.event_surface_parameters_after_clock(false);
        let fixed_pre = problem.event_surface_parameters_after_clock(true);
        let root_lanes: BTreeSet<_> = roots.iter().filter_map(|root| root.memory).collect();
        let mut runs: Vec<SurfaceRun> = Vec::new();
        for (packed, &source) in lanes.iter().enumerate() {
            let scope = if root_lanes.contains(&source)
                || fixed_pre.as_ref().is_none_or(|live| live.contains(&source))
            {
                SurfaceScope::FixedPre
            } else if after_clock
                .as_ref()
                .is_none_or(|live| live.contains(&source))
            {
                SurfaceScope::AfterClock
            } else {
                SurfaceScope::Full
            };
            if let Some(run) = runs.last_mut()
                && run.source.checked_add(run.count) == Some(source)
                && run.scope == scope
            {
                run.count += 1;
            } else {
                runs.push(SurfaceRun {
                    source,
                    packed,
                    count: 1,
                    scope,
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

    #[test]
    fn histories_keep_the_slots_writable_in_each_event_scope() {
        use crate::{
            DiscreteEventPreMode, DiscreteRowRole, GuardedAssignmentProgram,
            IntegratorHistoryEffect, LinearOp, PeriodicEventSchedule, PreParamBinding,
            PreParamSource,
        };
        use rumoca_core::{SourceId, Span};

        let mut problem = SolveProblem {
            layout: VarLayout::from_parts(Default::default(), 0, 32),
            ..Default::default()
        };
        problem.clocks.periodic_event_schedules =
            vec![PeriodicEventSchedule::from_seconds(0.1, 0.0).unwrap()];
        let clock = problem.clocks.periodic_clock_id(0);
        let provenance = Span::from_offsets(SourceId::from_source_name("surface.mo"), 0, 1)
            .require_provenance("surface fixture")
            .unwrap();
        problem.discrete.guarded_assignments = vec![
            GuardedAssignmentProgram::checked(
                vec![
                    LinearOp::LoadP { dst: 0, index: 0 },
                    LinearOp::StoreOutput { src: 0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
                provenance,
                [(crate::scalar_slot_p(3), 2)],
                DiscreteRowRole::Equation,
                DiscreteEventPreMode::FollowCurrent,
                false,
                IntegratorHistoryEffect::Preserve,
                clock.into_iter().collect(),
            )
            .unwrap(),
        ];
        problem.discrete.runtime_assignment_targets =
            vec![crate::scalar_slot_p(4), crate::scalar_slot_p(6)];
        problem.solve_layout.pre_param_bindings = [5, 6]
            .map(|dest_p_index| PreParamBinding {
                dest_p_index,
                source: PreParamSource::P { index: 3 },
                clock_schedule: None,
            })
            .into();
        problem.events.root_relation_memory_targets = vec![Some(crate::scalar_slot_p(7))];
        let history = SurfaceParameters::new(&problem, &[root(Some(7))]).unwrap();
        assert_eq!(history.root_offsets, [Some(4)]);
        assert_eq!(
            history
                .runs
                .iter()
                .map(|run| (run.source, run.packed, run.count, run.scope))
                .collect::<Vec<_>>(),
            [
                (3, 0, 1, SurfaceScope::Full),
                (4, 1, 1, SurfaceScope::FixedPre),
                (5, 2, 1, SurfaceScope::AfterClock),
                (6, 3, 2, SurfaceScope::FixedPre),
            ],
        );
    }
}
