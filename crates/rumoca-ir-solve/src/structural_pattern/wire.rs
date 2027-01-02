//! Structural pattern storage wire: only conservative Full claims may decode publicly.

use super::*;
use serde::Deserializer;

/// Current-wire mirror of [`PatternProvenance`]. Decoding a value of this type
/// proves nothing on its own; [`PatternProvenanceWire::checked`] is the single
/// bridge back to a certified provenance.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct PatternProvenanceWire {
    derivation: PatternDerivation,
    span: Span,
}

impl PatternProvenanceWire {
    fn checked(self) -> Result<PatternProvenance, StructuralPatternError> {
        PatternProvenance::derived(self.derivation, self.span)
    }
}

/// Current-wire mirror of [`PatternRepresentation`]. Its serialized form is
/// identical, but a decoded value is only a representation *claim* until one of
/// the checked [`StructuralPattern`] constructors accepts it.
#[derive(Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
enum PatternRepresentationWire {
    Empty,
    Full,
    Diagonal,
    Banded {
        lower_bandwidth: u32,
        upper_bandwidth: u32,
    },
    Csr {
        row_offsets: Box<[u32]>,
        column_indices: Box<[u32]>,
    },
    Affine {
        domain: StructuredIndexDomain,
        row_start: u32,
        column_maps: Box<[AffineColumnMap]>,
    },
    Stacked {
        segments: Box<[stacked::PatternSegmentWire]>,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct StructuralPatternWire {
    rows: u32,
    columns: u32,
    representation: PatternRepresentationWire,
    provenance: PatternProvenanceWire,
}

impl StructuralPatternWire {
    /// Rebuild a pattern from wire claims through the checked local
    /// constructors.
    ///
    /// SOLVE-C17 scope: this proves shape, bandwidth, and CSR integrity, and it
    /// refuses a dummy-span provenance. It does *not* prove that a sparse claim
    /// matches the relation its owner computes — no owner is reachable from
    /// here. Sparse replay is private storage testing, never a public claim.
    pub(super) fn replay(self) -> Result<StructuralPattern, StructuralPatternError> {
        let provenance = self.provenance.checked()?;
        let rows = self.rows as usize;
        let columns = self.columns as usize;
        match self.representation {
            PatternRepresentationWire::Empty => StructuralPattern::empty(rows, columns, provenance),
            PatternRepresentationWire::Full => StructuralPattern::full(rows, columns, provenance),
            PatternRepresentationWire::Diagonal => {
                StructuralPattern::diagonal(rows, columns, provenance)
            }
            PatternRepresentationWire::Banded {
                lower_bandwidth,
                upper_bandwidth,
            } => StructuralPattern::banded(
                rows,
                columns,
                lower_bandwidth,
                upper_bandwidth,
                provenance,
            ),
            PatternRepresentationWire::Csr {
                row_offsets,
                column_indices,
            } => StructuralPattern::csr(rows, columns, row_offsets, column_indices, provenance),
            PatternRepresentationWire::Affine {
                domain,
                row_start,
                column_maps,
            } => StructuralPattern::checked_affine(
                rows,
                columns,
                domain,
                row_start,
                column_maps,
                provenance,
            ),
            PatternRepresentationWire::Stacked { segments } => StructuralPattern::checked_stacked(
                rows,
                columns,
                segments
                    .into_vec()
                    .into_iter()
                    .map(stacked::PatternSegmentWire::replay)
                    .collect::<Result<_, _>>()?,
                provenance,
            ),
        }
    }
}

impl<'de> Deserialize<'de> for StructuralPattern {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let claim = StructuralPatternWire::deserialize(deserializer)?;
        if !matches!(claim.representation, PatternRepresentationWire::Full) {
            return Err(serde::de::Error::custom(
                "sparse structural pattern requires its checked semantic owner; standalone wire claims are not certificates",
            ));
        }
        claim.replay().map_err(serde::de::Error::custom)
    }
}
