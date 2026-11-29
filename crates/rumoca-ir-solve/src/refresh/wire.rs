//! The checked wire decoding of the continuous refresh owners.

use serde::{Deserialize, Deserializer};

use super::{ContinuousRefreshOwners, RefreshPlan};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ContinuousRefreshOwnersWire {
    compact_projection: Option<crate::ProjectionBlocks>,
    algebraic: RefreshPlan,
    derivative: RefreshPlan,
    root: RefreshPlan,
    event: RefreshPlan,
    accepted_step_assertions: RefreshPlan,
    clock_events: Vec<RefreshPlan>,
}

impl<'de> Deserialize<'de> for ContinuousRefreshOwners {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let wire = ContinuousRefreshOwnersWire::deserialize(deserializer)?;
        if let Some(blocks) = wire.compact_projection {
            return Self::from_compact_wire(
                blocks,
                [
                    wire.algebraic,
                    wire.derivative,
                    wire.root,
                    wire.event,
                    wire.accepted_step_assertions,
                ],
                wire.clock_events,
            )
            .map_err(serde::de::Error::custom);
        }
        Self::checked(
            wire.algebraic,
            wire.derivative,
            wire.root,
            wire.event,
            wire.accepted_step_assertions,
            wire.clock_events,
        )
        .map_err(serde::de::Error::custom)
    }
}
