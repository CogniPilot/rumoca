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
    /// The event iteration's surface history, live across all its passes.
    event_surface: usize,
    /// The relation settle's surface history, live within one event pass.
    relation_surface: usize,
}

#[derive(Default)]
struct SnapshotWidths {
    coordinates: usize,
    held: usize,
    committed: usize,
    /// One surface history: its window of coordinate and parameter slots.
    surface: usize,
}

/// What the event commit snapshots: the whole parameter vector when the
/// pre commit needs it, and the surface history width.
pub(in crate::fmi) struct EventSnapshots {
    pub(in crate::fmi) commit: bool,
    pub(in crate::fmi) surface: usize,
}

impl EventWorkspace {
    pub fn bytes(&self) -> Option<usize> {
        self.extent.checked_mul(8)
    }
}

pub(in crate::fmi) struct EventWorkspaceRequest {
    lifetimes: [WorkspaceLifetime; 13],
}

impl EventWorkspaceRequest {
    pub(super) fn new(
        discrete: usize,
        guarded: usize,
        history: usize,
        seed_history: usize,
        problem: &SolveProblem,
        snapshots: EventSnapshots,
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
                committed: if snapshots.commit {
                    problem.layout.p_scalars().max(1)
                } else {
                    0
                },
                surface: snapshots.surface,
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
        // checkpoints stay disjoint from all nested event evaluations, and
        // so do both surface histories: the relation settle's opens inside
        // an event pass while the event iteration's is open.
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
            WorkspaceLifetime {
                width: snapshots.surface,
                first: 0,
                last: 4,
            },
            WorkspaceLifetime {
                width: snapshots.surface,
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
            event_surface: offsets[11],
            relation_surface: offsets[12],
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

    #[test]
    fn both_surface_histories_take_their_own_checked_ranges() {
        let request = EventWorkspaceRequest::from_widths(
            3,
            5,
            6,
            7,
            9,
            11,
            SnapshotWidths {
                coordinates: 2,
                held: 1,
                committed: 4,
                surface: 13,
            },
        );
        let (offsets, extent) = crate::workspace_ranges::fixture_first_fit(request.lifetimes());
        // `check` refuses any two ranges with overlapping lifetimes that
        // share a cell; both histories are live for the whole event.
        let workspace = request.check(&offsets, extent).unwrap();
        assert!(workspace.event_surface.abs_diff(workspace.relation_surface) >= 13);
        assert!(workspace.event_surface.max(workspace.relation_surface) + 13 <= extent);
    }
}
