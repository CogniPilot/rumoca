use serde::Serialize;

use crate::SolveProblem;
use crate::workspace_ranges::{WorkspaceLifetime, check_ranges};

/// Offsets in double cells in the model instance's event workspace.
#[derive(Debug, Serialize)]
pub struct EventWorkspace {
    extent: usize,
    discrete: usize,
    guarded: usize,
    history: usize,
    registers: usize,
    conditional: usize,
    seed_history: usize,
    projection: usize,
    held: usize,
    committed: usize,
    interval: usize,
    probe: usize,
}

#[derive(Default)]
struct SnapshotWidths {
    coordinates: usize,
    held: usize,
    committed: usize,
}

impl EventWorkspace {
    pub fn bytes(&self) -> Option<usize> {
        self.extent.checked_mul(8)
    }
}

pub(in crate::fmi) struct EventWorkspaceRequest {
    lifetimes: [WorkspaceLifetime; 11],
}

impl EventWorkspaceRequest {
    pub(super) fn new(
        discrete: usize,
        guarded: usize,
        history: usize,
        seed_history: usize,
        problem: &SolveProblem,
        snapshot_commit: bool,
        conditional: usize,
    ) -> Self {
        let system = &problem.discrete;
        let registers = std::iter::once(system.rhs.max_register_count())
            .chain(
                system
                    .guarded_assignments
                    .iter()
                    .map(|program| program.register_count()),
            )
            .map(|count| count.max(1))
            .max()
            .unwrap_or(0);
        Self::from_widths(
            discrete,
            guarded,
            history,
            registers,
            conditional,
            seed_history,
            SnapshotWidths {
                coordinates: problem.layout.y_scalars().max(1),
                held: problem.events.condition_memory_parameter_indices.len(),
                committed: if snapshot_commit {
                    problem.layout.p_scalars().max(1)
                } else {
                    0
                },
            },
        )
    }

    fn from_widths(
        discrete: usize,
        guarded: usize,
        history: usize,
        registers: usize,
        conditional: usize,
        seed_history: usize,
        snapshots: SnapshotWidths,
    ) -> Self {
        // Both snapshots and the active call stay live during discrete
        // evaluation. The history snapshot is taken in a separate call.
        // Initialization seed history and the co-simulation coordinate
        // checkpoints stay disjoint from all nested event evaluations.
        let lifetimes = [
            WorkspaceLifetime {
                width: discrete,
                first: 0,
                last: 0,
            },
            WorkspaceLifetime {
                width: guarded,
                first: 0,
                last: 0,
            },
            WorkspaceLifetime {
                width: history,
                first: 1,
                last: 1,
            },
            WorkspaceLifetime {
                width: registers,
                first: 0,
                last: 0,
            },
            WorkspaceLifetime {
                width: conditional,
                first: 0,
                last: 0,
            },
            WorkspaceLifetime {
                width: seed_history,
                first: 0,
                last: 4,
            },
            WorkspaceLifetime {
                width: snapshots.coordinates,
                first: 2,
                last: 2,
            },
            WorkspaceLifetime {
                width: snapshots.held,
                first: 3,
                last: 3,
            },
            WorkspaceLifetime {
                width: snapshots.committed,
                first: 4,
                last: 4,
            },
            WorkspaceLifetime {
                width: snapshots.coordinates,
                first: 0,
                last: 4,
            },
            WorkspaceLifetime {
                width: snapshots.coordinates,
                first: 0,
                last: 4,
            },
        ];
        Self { lifetimes }
    }

    pub(in crate::fmi) fn lifetimes(&self) -> &[WorkspaceLifetime] {
        &self.lifetimes
    }

    pub(in crate::fmi) fn check(&self, offsets: &[usize], extent: usize) -> Option<EventWorkspace> {
        check_ranges(&self.lifetimes, offsets, extent)?;
        Some(EventWorkspace {
            extent,
            discrete: offsets[0],
            guarded: offsets[1],
            history: offsets[2],
            registers: offsets[3],
            conditional: offsets[4],
            seed_history: offsets[5],
            projection: offsets[6],
            held: offsets[7],
            committed: offsets[8],
            interval: offsets[9],
            probe: offsets[10],
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn simultaneous_output_snapshots_are_disjoint_and_history_reuses_them() {
        let request =
            EventWorkspaceRequest::from_widths(3, 5, 6, 7, 9, 257, SnapshotWidths::default());
        let (offsets, extent) = crate::workspace_ranges::fixture_first_fit(request.lifetimes());
        let workspace = request.check(&offsets, extent).unwrap();
        assert_eq!(
            (
                workspace.discrete,
                workspace.guarded,
                workspace.history,
                workspace.registers,
                workspace.conditional,
                workspace.seed_history,
                workspace.extent,
            ),
            (0, 3, 0, 8, 15, 24, 281),
        );
    }
}
