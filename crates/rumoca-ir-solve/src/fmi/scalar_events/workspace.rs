use serde::Serialize;

use crate::workspace_ranges::{WorkspaceLifetime, place_workspace_ranges};

/// Offsets measured in double cells in the model instance's event workspace.
#[derive(Debug, Serialize)]
pub(super) struct EventWorkspace {
    extent: usize,
    discrete: usize,
    guarded: usize,
    history: usize,
}

impl EventWorkspace {
    pub(super) fn bytes(&self) -> Option<usize> {
        self.extent.checked_mul(8)
    }

    pub(super) fn new(
        discrete: usize,
        guarded: usize,
        history: usize,
    ) -> Result<Self, &'static str> {
        // Both output staging ranges stay live until the discrete owner has
        // finished. The history advance takes its snapshot in a separate call.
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
        ];
        let (offsets, extent) = place_workspace_ranges(&lifetimes)
            .ok_or("the scalar event workspace exceeds addressable storage")?;
        Ok(Self {
            extent,
            discrete: offsets[0],
            guarded: offsets[1],
            history: offsets[2],
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn simultaneous_output_snapshots_are_disjoint_and_history_reuses_them() {
        let workspace = EventWorkspace::new(3, 5, 6).unwrap();
        assert_eq!(
            (
                workspace.discrete,
                workspace.guarded,
                workspace.history,
                workspace.extent
            ),
            (0, 3, 0, 8),
        );
    }
}
