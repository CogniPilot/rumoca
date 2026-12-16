//! Judging a matched comparison fixture against the other generators' frozen
//! artifacts.
//!
//! The reference generators are weighed once, under this gate's cross profile, and their
//! numbers are frozen in the manifest beside the hashes of what was weighed, so
//! a run never installs or executes another generator. Everything here is a
//! pure function of those numbers: the red controls are unit tests that run
//! without a cross compiler.
//!
//! A reference is either a size the artifact stays below (`bound`), or a
//! size it is working toward (`target`). A goal is reported on every run, with the ratio,
//! so the gap stays visible; while it is open, the row's own fall-only text
//! ceiling is what keeps the artifact from drifting further away. When the
//! artifact reaches a target, the same change records it as `bound`.

use super::manifest::{Comparison, ReferenceGate};

/// The blocking findings and the always-printed notes for one artifact size.
pub(crate) struct Judged {
    pub(crate) findings: Vec<String>,
    pub(crate) notes: Vec<String>,
}

/// Judge `text_bytes`, the artifact's code plus read-only data, against every
/// reference generator of `comparison`.
pub(crate) fn judge(comparison: &Comparison, text_bytes: u64) -> Judged {
    let mut findings = Vec::new();
    let mut notes = Vec::new();
    for reference in &comparison.references {
        let line = format!(
            "{} {}: recorded {} B, this artifact {text_bytes} B, size ratio {}",
            reference.generator,
            reference.version,
            reference.text_bytes,
            ratio(text_bytes, reference.text_bytes)
        );
        match reference.gate {
            ReferenceGate::Bound if text_bytes >= reference.text_bytes => findings.push(format!(
                "at or above the recorded size of {line}. The row keeps this artifact below \
                 that size, so the change needs a look"
            )),
            ReferenceGate::Bound => notes.push(format!("below {line}")),
            ReferenceGate::Target if text_bytes < reference.text_bytes => {
                notes.push(format!("target reached, record it as `bound`: {line}"))
            }
            ReferenceGate::Target => notes.push(format!("target: {line}")),
        }
    }
    Judged { findings, notes }
}

/// This artifact's size over the reference's.
fn ratio(ours: u64, theirs: u64) -> String {
    format!("{:.4}", ours as f64 / theirs.max(1) as f64)
}
