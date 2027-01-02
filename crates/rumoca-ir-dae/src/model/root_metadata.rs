//! Root declaration and native table resource metadata checked before construction.

use super::*;

/// A root class declared `partial` (MLS §4.6), and where its name is declared
/// when the source records it. Partial-ness never depends on the span: a root
/// without a recorded location is still partial, and its refusal is unspanned.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct PartialRoot {
    pub span: Option<rumoca_core::Span>,
}

/// Root declaration evidence supplied by the source semantic owner. This tag
/// is required on wire replay (not an optional flag). It describes the DAE's
/// declaration, not the authenticity of arbitrary source text in a wire.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub enum DaeRootKind {
    Complete { span: Option<Span> },
    Partial(PartialRoot),
}

impl DaeRootKind {
    pub fn span(self) -> Option<Span> {
        match self {
            Self::Complete { span } => span,
            Self::Partial(root) => root.span,
        }
    }
}

pub(super) fn check(
    source_map: &SourceMap,
    root_kind: DaeRootKind,
    external_tables: &[ExternalTableData],
) -> Result<(), DaeConstructionError> {
    if let Some(span) = root_kind.span() {
        construction_checks::check_provenance(source_map, DaeProvenance::source(span)?)?;
    }
    rumoca_core::table_runtime::validate_table_catalog(external_tables)
        .map_err(|table_id| DaeConstructionError::InvalidExternalTableMetadata { table_id })
}
