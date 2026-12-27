//! Host facts sampled once at the initialization instant (SPEC_0040 DAE-C24).

use serde::{Deserialize, Serialize};

/// Origin of one compiler-owned scalar Integer parameter. The host supplies
/// the value when an instance enters Initialization Mode.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum InitializationInput {
    MillisecondsOfDay,
    ProcessId,
}
