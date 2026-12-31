// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Target policy for derivative products of checked Solve calls.
//!
//! A target opts in to different floating-point contraction orders by
//! supplying this table. With no table, existing reverse entries are unchanged.

use crate::CodegenError;
use rumoca_phase_schedule::differentiation::{Candidates, Direction, Estimate};
use serde::Deserialize;
use std::{collections::BTreeSet, num::NonZeroU64};

/// The mode constrains an implementation, never the product's signature.
#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum Mode {
    #[default]
    Auto,
    Forward,
    Reverse,
}

impl Mode {
    pub(crate) fn forced(self) -> Option<Direction> {
        match self {
            Self::Auto => None,
            Self::Forward => Some(Direction::Forward),
            Self::Reverse => Some(Direction::Reverse),
        }
    }
}

/// A pair of measured or predicted whole-product costs for one retained
/// owner on the same model, device, batch and arithmetic profile.
#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Costs {
    pub family: u32,
    pub forward_ns: NonZeroU64,
    pub reverse_ns: NonZeroU64,
    pub forward_bytes: Option<u64>,
    pub reverse_bytes: Option<u64>,
}

impl Costs {
    pub(crate) fn candidates(self) -> Candidates {
        let measured = |time: NonZeroU64, bytes: Option<u64>| Estimate {
            fixed: time.get(),
            per_sweep: 0,
            peak_bytes: bytes.unwrap_or(u64::MAX),
        };
        Candidates {
            forward: Some(measured(self.forward_ns, self.forward_bytes)),
            reverse: Some(measured(self.reverse_ns, self.reverse_bytes)),
        }
    }
}

/// Whole-call timings take priority over the untimed structural estimate.
/// Restricting the working set requires byte estimates for the invocation.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct Policy {
    pub mode: Mode,
    /// Contract product-rule terms together before the sum in forward sweeps.
    /// Select this explicitly because it changes floating-point rounding.
    pub paired_tangents: bool,
    pub max_workspace_bytes: Option<u64>,
    pub costs: Vec<Costs>,
}

impl Policy {
    pub fn validate(&self) -> Result<(), CodegenError> {
        let mut seen = BTreeSet::new();
        for cost in &self.costs {
            if !seen.insert(cost.family) {
                return Err(CodegenError::template(format!(
                    "duplicate differentiation costs for family {}",
                    cost.family
                )));
            }
            if cost.forward_bytes.is_some() != cost.reverse_bytes.is_some()
                || (self.max_workspace_bytes.is_some() && cost.forward_bytes.is_none())
            {
                return Err(CodegenError::template(
                    "differentiation needs paired forward_bytes and reverse_bytes",
                ));
            }
        }
        Ok(())
    }
}
