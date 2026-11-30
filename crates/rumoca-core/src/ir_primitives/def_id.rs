//! [`DefId`]: the identity of a declaration, and how it travels.

use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::fmt::{Display, Formatter};

/// The identity of a declaration (a class, a component, a builtin, a loop
/// iterator).
///
/// Name resolution derives it from what the declaration is, so the same
/// declaration has the same DefId in every session and on every machine. It is
/// a 64-bit value with no meaning in its size or order.
///
/// In a human-readable format (JSON) it is written as a decimal string: a JSON
/// number is exact only up to 2^53 in JavaScript, and a JSON number is refused
/// on read, so no writer can emit one unnoticed. In a binary format it is the
/// plain `u64`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct DefId(pub u64);

impl Serialize for DefId {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            serializer.collect_str(&self.0)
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
        let text = String::deserialize(deserializer)?;
        // Only the form the writer emits: no sign, no leading zero.
        text.parse()
            .ok()
            .filter(|value: &u64| value.to_string() == text)
            .map(Self)
            .ok_or_else(|| {
                serde::de::Error::custom(format!(
                    "declaration id `{text}` is not a decimal 64-bit number"
                ))
            })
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
