// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The actor manifest travels with checkpoints and training measurements.

use serde::{Deserialize, Serialize};

pub(crate) const FILE: &str = "actor-shape.toml";

#[derive(Debug, Clone, Copy, Serialize, Deserialize, Eq, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Ports {
    pub goals: u32,
    pub latent: u32,
    pub history: u32,
}

impl Ports {
    // Width-only manifests predate configurable ports. Their ABI is fixed.
    pub(crate) const fn carry() -> Self {
        Self {
            goals: 10 * 68 + 51 + 5 * 11,
            latent: 32,
            history: 957,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, Eq, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Actor {
    pub actor_hidden: Vec<u32>,
    #[serde(default = "Ports::carry")]
    pub ports: Ports,
}
