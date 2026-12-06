//! The confidence of a declared `start` as an initialization guess.
//!
//! MLS 3.7 §8.6 leaves a start without `fixed = true` a guess, and its
//! non-normative §8.6.2 "Start Value Recommended Priority" ranks such guesses by
//! where in the model component hierarchy they were written. These are the two
//! values that ranking travels as: where a start was written, as instantiation
//! records it, and how confident it is, as the initialization planner reads it.

use serde::{Deserialize, Serialize};

/// Where a declared `start` was written, for MLS §8.6.2. A variable whose
/// declaration writes no start anywhere has no origin at all.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum StartOrigin {
    /// Set or modified on this level of the model component hierarchy: 1 for
    /// the top-level model, one more for each component level below it.
    Level(u32),
    /// Given only by the type of the variable, which is on no level.
    Type,
}

/// How confident a guessed `start` is, after the non-normative procedure of
/// MLS §8.6.2 "Start Value Recommended Priority".
///
/// The model component hierarchy gives every component a level: 1 for the
/// top-level model and one more for each level below it. A start set or
/// modified on level i has confidence number i, and a lower number is more
/// confident. A start that is exactly a parameter takes the lowest number along
/// that parameter's chain of bindings; the start's own level then only breaks a
/// tie.
///
/// The derived order is the confidence order: the more confident start is the
/// smaller value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct StartConfidence {
    /// The confidence number: the lowest level along the chain of parameter
    /// bindings of a start that is exactly a parameter, and otherwise the level
    /// the start itself was set on.
    pub number: u32,
    /// The level the start attribute itself was set on.
    pub own_level: u32,
}

impl StartConfidence {
    /// A start that no level of the component hierarchy set: it comes from the
    /// type of the variable. §8.6.2 gives it no number, so it ranks below every
    /// start that has one.
    pub const FROM_TYPE: Self = Self {
        number: u32::MAX,
        own_level: u32::MAX,
    };

    /// The confidence of a start set on `own_level`. `chain_level` is the
    /// lowest level along its parameter binding chain when the start is exactly
    /// a parameter; §8.6.2 uses that number directly, not only to break a tie.
    #[must_use]
    pub fn on_level(own_level: u32, chain_level: Option<u32>) -> Self {
        Self {
            number: chain_level.unwrap_or(own_level),
            own_level,
        }
    }
}
