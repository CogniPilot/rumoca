//! Canonical nonzero identity of a reusable function conditional frame.

use serde::{Deserialize, Serialize};

/// Block-local identity issued only for an exact reusable function call frame.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FunctionConditionalOwnerId(u64);

impl Serialize for FunctionConditionalOwnerId {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            serializer.collect_str(&self.0)
        } else {
            serializer.serialize_u64(self.0)
        }
    }
}

impl<'de> Deserialize<'de> for FunctionConditionalOwnerId {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let raw = if deserializer.is_human_readable() {
            let text = String::deserialize(deserializer)?;
            text.parse::<u64>()
                .ok()
                .filter(|raw| raw.to_string() == text)
                .ok_or_else(|| {
                    serde::de::Error::custom("noncanonical function conditional owner identity")
                })?
        } else {
            u64::deserialize(deserializer)?
        };
        Self::checked(raw)
            .ok_or_else(|| serde::de::Error::custom("zero function conditional owner identity"))
    }
}

impl FunctionConditionalOwnerId {
    pub const fn checked(raw: u64) -> Option<Self> {
        if raw == 0 { None } else { Some(Self(raw)) }
    }

    pub const fn get(self) -> u64 {
        self.0
    }
}
