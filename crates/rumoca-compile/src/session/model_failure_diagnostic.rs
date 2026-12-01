//! The per-model failure record a strict compile hands to its callers.

use super::FailedPhase;
use rumoca_core::{Diagnostic as CommonDiagnostic, Label};
use serde::{Deserialize, Deserializer, Serialize};

/// Failure diagnostic for a single model in a strict-reachable-with-recovery pass.
///
/// This record is the whole of what a CLI consumer gets to render, so it carries
/// the originating diagnostic's *entire* label set and note list, not just the
/// span the report anchors on. A phase error such as `EF026` states two facts —
/// the offending `connect` endpoint and the declaration that has no such
/// dimension — and a phase error's `help(...)` text arrives in `notes`
/// (`rumoca_core::miette_phase_error_to_diagnostic` puts it there). Keeping only
/// the anchor here would leave both visible to the LSP and the API, which read
/// the diagnostic directly, and invisible to everyone who runs the compiler.
///
/// The label and note lists are `serde(default)` so failure records serialized
/// by an older build still deserialize.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModelFailureDiagnostic {
    pub model_name: String,
    pub phase: Option<FailedPhase>,
    pub error_code: Option<String>,
    pub error: String,
    /// Where the rendered report anchors. Records written before this was a
    /// stated kind carried `primary_label`, which still loads.
    #[serde(alias = "primary_label", deserialize_with = "deserialize_anchor")]
    pub anchor: FailureAnchor,
    /// Every other label of the originating diagnostic, in diagnostic order.
    #[serde(default)]
    pub secondary_labels: Vec<Label>,
    /// The originating diagnostic's notes, including its help text.
    #[serde(default)]
    pub notes: Vec<String>,
}

impl ModelFailureDiagnostic {
    /// The label the rendered report anchors on, when the failure has one.
    pub fn primary_label(&self) -> Option<&Label> {
        match &self.anchor {
            FailureAnchor::At(label) => Some(label),
            FailureAnchor::NotInSource | FailureAnchor::Unlabelled => None,
        }
    }

    /// Split `diagnostic`'s labels into the anchor label and everything else.
    ///
    /// The anchor is the first primary label, falling back to the first label of
    /// any kind. `None` means the diagnostic named no source location at all,
    /// which callers treat as "not renderable against a source".
    pub(crate) fn split_labels(diagnostic: &CommonDiagnostic) -> Option<(Label, Vec<Label>)> {
        let anchor = diagnostic
            .labels
            .iter()
            .position(|label| label.primary)
            .or_else(|| (!diagnostic.labels.is_empty()).then_some(0))?;
        let secondary = diagnostic
            .labels
            .iter()
            .enumerate()
            .filter(|(index, _)| *index != anchor)
            .map(|(_, label)| label.clone())
            .collect();
        Some((diagnostic.labels[anchor].clone(), secondary))
    }
}

/// Where a failure stands in the source, as the failure states it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum FailureAnchor {
    /// The label the rendered report anchors on.
    At(Label),
    /// Stated by the site that raised the failure, and only there: nothing in
    /// any source stands for it (a requested class that is not defined). Never
    /// a fallback for a diagnostic whose labels went missing.
    NotInSource,
    /// The originating diagnostic carried no label. That is a compiler bug,
    /// and the report says so.
    Unlabelled,
}

impl FailureAnchor {
    /// The anchor of a diagnostic's label, if it had one.
    pub fn from_label(label: Option<Label>) -> Self {
        label.map_or(Self::Unlabelled, Self::At)
    }
}

/// A stated anchor, or a `primary_label` written by an older build (`null`
/// was a failure with no label).
fn deserialize_anchor<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<FailureAnchor, D::Error> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Wire {
        Stated(FailureAnchor),
        Legacy(Option<Label>),
    }
    Ok(match Wire::deserialize(deserializer)? {
        Wire::Stated(anchor) => anchor,
        Wire::Legacy(label) => FailureAnchor::from_label(label),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{PrimaryLabel, SourceId, Span};

    fn span(start: usize, end: usize) -> Span {
        Span::from_offsets(
            SourceId::from_source_name("model_failure_diagnostic_tests.mo"),
            start,
            end,
        )
    }

    /// The anchor is the primary label wherever it sits in the list, and every
    /// other label survives in diagnostic order.
    #[test]
    fn split_labels_anchors_on_the_primary_and_keeps_the_rest() {
        let diagnostic = CommonDiagnostic::error(
            "EF026",
            "two locations",
            PrimaryLabel::new(span(10, 20)).with_message("endpoint"),
        )
        .with_label(Label::secondary(span(0, 5)).with_message("declaration"));

        let (primary, secondary) =
            ModelFailureDiagnostic::split_labels(&diagnostic).expect("labeled diagnostic");
        assert_eq!(primary.span, span(10, 20));
        assert_eq!(secondary.len(), 1);
        assert_eq!(secondary[0].message.as_deref(), Some("declaration"));
    }

    /// A diagnostic that names no source cannot be rendered against one.
    #[test]
    fn split_labels_reports_a_label_less_diagnostic() {
        let diagnostic = CommonDiagnostic::global_error("EI000", "no source");
        assert!(ModelFailureDiagnostic::split_labels(&diagnostic).is_none());
    }

    fn failure(anchor: FailureAnchor) -> ModelFailureDiagnostic {
        ModelFailureDiagnostic {
            model_name: "M".to_string(),
            phase: None,
            error_code: Some("ER100".to_string()),
            error: "refused".to_string(),
            anchor,
            secondary_labels: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// A record an older build wrote, with `primary_label`, still loads: a label
    /// is that anchor, and `null` was a failure with no label.
    #[test]
    fn a_legacy_primary_label_loads_as_its_anchor() {
        let label = Label::primary(span(3, 7)).with_message("here");
        let mut legacy = serde_json::to_value(failure(FailureAnchor::Unlabelled)).unwrap();
        let object = legacy.as_object_mut().unwrap();
        object.remove("anchor");
        object.insert(
            "primary_label".into(),
            serde_json::to_value(&label).unwrap(),
        );
        let loaded: ModelFailureDiagnostic = serde_json::from_value(legacy.clone()).unwrap();
        assert_eq!(
            loaded.primary_label().map(|label| label.span),
            Some(span(3, 7))
        );

        legacy["primary_label"] = serde_json::Value::Null;
        let loaded: ModelFailureDiagnostic = serde_json::from_value(legacy).unwrap();
        assert!(matches!(loaded.anchor, FailureAnchor::Unlabelled));
    }

    /// Every stated anchor survives a round trip.
    #[test]
    fn a_stated_anchor_round_trips() {
        for anchor in [
            FailureAnchor::At(Label::primary(span(1, 2))),
            FailureAnchor::NotInSource,
            FailureAnchor::Unlabelled,
        ] {
            let text = serde_json::to_string(&failure(anchor.clone())).unwrap();
            let loaded: ModelFailureDiagnostic = serde_json::from_str(&text).unwrap();
            assert_eq!(format!("{:?}", loaded.anchor), format!("{anchor:?}"));
        }
    }
}
