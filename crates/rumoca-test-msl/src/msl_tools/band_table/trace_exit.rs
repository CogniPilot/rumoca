//! The comparator's typed record of a candidate it did not compare.

use rumoca_sim::sim_trace_compare::TraceCertificationProfile;
use serde::{Deserialize, Serialize};

use super::{ExitReason, SIM_OK_STATUS};

/// Simulation status that admits a model to the comparator's candidate cohort.
pub fn is_trace_candidate(status: Option<&str>) -> bool {
    status == Some(SIM_OK_STATUS)
}

/// How the comparator classified a candidate it did not compare.
///
/// The comparator writes this into `sim_trace_comparison.json` beside the
/// human-readable detail. It exists because attribution has to be decided where
/// the knowledge is: only the comparator knows whether a missing trace was
/// rumoca's gap or OMC's, and whether a `skipped` model was skipped by policy or
/// because the comparison itself blew up. Reading either back off a free-text
/// reason string is how a solver regression got filed as a policy exclusion.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TraceExitKind {
    /// Excluded by the tracked policy list before any trace was loaded.
    PolicyExcluded,
    /// The comparator ran on this model and failed.
    ComparatorFailed,
    /// The comparator ran and found nothing to compare: the two traces share no
    /// variable with comparable samples. Distinct from a comparator failure
    /// because it is a property of the traces, not a defect in the comparator.
    NoComparableSamples,
    /// Pointwise comparison is non-identifying for this trace. This is an
    /// uncertified proof obligation, not an agreement band or policy skip.
    TraceNonidentifiable,
    /// Rumoca produced no usable trace for a model it reported as simulated.
    RumocaTraceMissing,
    /// The OMC reference trace is missing or unusable.
    OmcTraceMissing,
    /// The OMC reference has an excursion channel but no usable tight
    /// reference, which the excursion rule needs to score it.
    TightReferenceMissing,
}

/// The comparator writes one of these maps for each non-comparison.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::msl_tools) enum TraceExitMap {
    Skipped,
    MissingTrace,
    Nonidentifiable,
}

impl TraceExitKind {
    pub(in crate::msl_tools) fn outcome_map(self) -> TraceExitMap {
        match self {
            Self::PolicyExcluded | Self::ComparatorFailed | Self::NoComparableSamples => {
                TraceExitMap::Skipped
            }
            Self::RumocaTraceMissing | Self::OmcTraceMissing | Self::TightReferenceMissing => {
                TraceExitMap::MissingTrace
            }
            Self::TraceNonidentifiable => TraceExitMap::Nonidentifiable,
        }
    }

    pub(super) fn exit_reason(self) -> ExitReason {
        match self {
            Self::PolicyExcluded => ExitReason::Excluded,
            Self::ComparatorFailed => ExitReason::ComparatorFailed,
            Self::NoComparableSamples => ExitReason::NoComparableSamples,
            Self::TraceNonidentifiable => ExitReason::TraceNonidentifiable,
            Self::RumocaTraceMissing => ExitReason::RumocaTraceMissing,
            Self::OmcTraceMissing | Self::TightReferenceMissing => ExitReason::ReferenceMissing,
        }
    }
}

/// One comparator-recorded non-comparison, as it appears on the wire.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TraceExitRecord {
    pub kind: TraceExitKind,
    pub detail: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub certification_profile: Option<TraceCertificationProfile>,
}

impl TraceExitRecord {
    /// Record a candidate the comparator did not compare.
    pub fn new(kind: TraceExitKind, detail: impl Into<String>) -> Self {
        Self {
            kind,
            detail: detail.into(),
            certification_profile: None,
        }
    }

    /// Record an explicitly uncertified pointwise proof boundary.
    pub fn trace_nonidentifiable(profile: TraceCertificationProfile) -> Self {
        Self {
            kind: TraceExitKind::TraceNonidentifiable,
            detail: format!(
                "pointwise trace certification is non-identifying ({:?}); replacement proof obligations remain outstanding",
                profile.reason()
            ),
            certification_profile: Some(profile),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_missing_tight_reference_records_the_omc_side_reason() {
        assert_eq!(
            TraceExitKind::TightReferenceMissing.exit_reason(),
            ExitReason::ReferenceMissing
        );
        assert_eq!(ExitReason::ReferenceMissing.as_str(), "reference_missing");
    }
}
