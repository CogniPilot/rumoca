//! [`DefId`]: the identity of a declaration, and how it travels.

use super::wide_id;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::fmt::{Display, Formatter};

/// The identity of a declaration (a class, a component, a builtin, a loop
/// iterator).
///
/// Name resolution derives it from what the declaration is, so the same
/// declaration has the same DefId in every session and on every machine. It is
/// a 64-bit value with no meaning in its size or order.
///
/// In a human-readable format (JSON) it is written as a decimal string
/// (SPEC_0007, the 64-bit id rule): a JSON
/// number is exact only up to 2^53 in JavaScript, and a JSON number is refused
/// on read, so no writer can emit one unnoticed. In a binary format it is the
/// plain `u64`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct DefId(pub u64);

impl Serialize for DefId {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            wide_id::write_text(self.0, serializer)
        } else {
            serializer.serialize_u64(self.0)
        }
    }
}

impl<'de> Deserialize<'de> for DefId {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        if !deserializer.is_human_readable() {
            return u64::deserialize(deserializer).map(Self);
        }
        wide_id::read_text(deserializer, "declaration id").map(Self)
    }
}

impl DefId {
    /// The DefId with this value. Name resolution derives a declaration's
    /// value from what it declares; no other code chooses one for a real
    /// declaration.
    pub fn new(index: u64) -> Self {
        Self(index)
    }

    /// The underlying value. It is an identity, not a position: its size and
    /// order mean nothing.
    pub fn index(&self) -> u64 {
        self.0
    }
}

impl Display for DefId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "DefId({})", self.0)
    }
}
