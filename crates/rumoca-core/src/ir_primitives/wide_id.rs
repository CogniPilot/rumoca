//! How a 64-bit id travels in a human-readable format (JSON): SPEC_0007,
//! "Every 64-bit id is a canonical decimal string in JSON".
//!
//! A JSON number is exact only up to 2^53 in JavaScript, so a 64-bit id is
//! written as its decimal string. Only that canonical form is read back: a
//! number is refused, so a writer that emitted one fails its own round trip.

use serde::{Deserialize, Deserializer, Serializer};

/// Write `value` as its decimal string.
pub(super) fn write_text<S: Serializer>(value: u64, serializer: S) -> Result<S::Ok, S::Error> {
    serializer.collect_str(&value)
}

/// Read the decimal string of a 64-bit value: no sign, no leading zero.
/// `what` names the id in the refusal.
pub(super) fn read_text<'de, D: Deserializer<'de>>(
    deserializer: D,
    what: &str,
) -> Result<u64, D::Error> {
    let text = String::deserialize(deserializer)?;
    text.parse()
        .ok()
        .filter(|value: &u64| value.to_string() == text)
        .ok_or_else(|| {
            serde::de::Error::custom(format!("{what} `{text}` is not a decimal 64-bit number"))
        })
}

/// The native table handle is a plain u64 in binary formats.
pub(super) fn serialize<S: Serializer>(value: &u64, serializer: S) -> Result<S::Ok, S::Error> {
    if serializer.is_human_readable() {
        write_text(*value, serializer)
    } else {
        serializer.serialize_u64(*value)
    }
}

pub(super) fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<u64, D::Error> {
    if deserializer.is_human_readable() {
        read_text(deserializer, "table id")
    } else {
        u64::deserialize(deserializer)
    }
}
