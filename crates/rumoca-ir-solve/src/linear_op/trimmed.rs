//! Finished programs without the spare capacity they were built with.
//!
//! A builder appends one operation at a time and leaves up to half of its list
//! unused. A finished program never grows, and a session keeps it for its
//! lifetime.

use serde::Deserialize;

use super::LinearOp;

pub(super) fn trimmed(mut ops: Vec<LinearOp>) -> Vec<LinearOp> {
    ops.shrink_to_fit();
    ops
}

pub(crate) fn trimmed_programs(mut programs: Vec<Vec<LinearOp>>) -> Vec<Vec<LinearOp>> {
    programs.iter_mut().for_each(Vec::shrink_to_fit);
    programs.shrink_to_fit();
    programs
}

pub(super) fn deserialize_trimmed<'de, D>(deserializer: D) -> Result<Vec<LinearOp>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    Vec::deserialize(deserializer).map(trimmed)
}
