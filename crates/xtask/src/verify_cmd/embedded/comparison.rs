//! Judging a matched comparison fixture against the other generators' frozen
//! artifacts.
//!
//! The competitors are weighed once, under this gate's cross profile, and their
//! numbers are frozen in the manifest beside the hashes of what was weighed, so
//! a run never installs or executes another generator. Everything here is a
//! pure function of those numbers: the red controls are unit tests that run
//! without a cross compiler.
//!
//! A competitor is either a line the artifact must stay under (`beat`), or a
//! goal not yet met (`goal`). A goal is reported on every run, with the ratio,
//! so the gap stays visible; while it is open, the row's own fall-only text
//! ceiling is what keeps the artifact from drifting further away. When the
//! fixture wins, the competitor becomes `beat` in the change that wins it.

use super::manifest::{Comparison, CompetitorGate};

/// The blocking findings and the always-printed notes for one artifact size.
pub(crate) struct Judged {
    pub(crate) findings: Vec<String>,
    pub(crate) notes: Vec<String>,
}

/// Judge `text_bytes`, the artifact's code plus read-only data, against every
/// competitor of `comparison`.
pub(crate) fn judge(comparison: &Comparison, text_bytes: u64) -> Judged {
    let mut findings = Vec::new();
    let mut notes = Vec::new();
    for competitor in &comparison.competitors {
        let ratio = ratio(text_bytes, competitor.text_bytes);
        let line = format!(
            "{} {}: {} B against this artifact's {text_bytes} B ({ratio})",
            competitor.generator, competitor.version, competitor.text_bytes
        );
        match competitor.gate {
            CompetitorGate::Beat if text_bytes >= competitor.text_bytes => findings.push(format!(
                "no longer smaller than {line}. This comparison is pinned as won; a change that \
                 gives it back fails here"
            )),
            CompetitorGate::Beat => notes.push(format!("beats {line}")),
            CompetitorGate::Goal if text_bytes < competitor.text_bytes => {
                notes.push(format!("goal met, pin it as `beat`: {line}"))
            }
            CompetitorGate::Goal => notes.push(format!("goal not yet met: {line}")),
        }
    }
    Judged { findings, notes }
}

/// How this artifact compares, as a multiple of the smaller of the two.
fn ratio(ours: u64, theirs: u64) -> String {
    if ours <= theirs {
        format!("{:.2}x smaller", theirs as f64 / ours.max(1) as f64)
    } else {
        format!("{:.2}x larger", ours as f64 / theirs.max(1) as f64)
    }
}
