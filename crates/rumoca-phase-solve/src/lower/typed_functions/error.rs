//! Keep source-language capability failures distinct from checked IR failures.

use rumoca_core::{Span, VarName};
use rumoca_ir_dae::{DaeView, ExternalFunctionView, FunctionId, IoInterface};
use rumoca_ir_solve as solve;

/// A failure while issuing the finite, source-owned pure-call graph.
#[derive(Debug, Clone)]
pub enum CallLoweringError {
    Construction(solve::SolveProgramConstructionError),
    UnsupportedProcedure {
        function: String,
        provenance: Span,
    },
    UnsupportedExternal {
        language: String,
        function: String,
        symbol: String,
        io_interface: Option<IoInterface>,
        provenance: Span,
    },
}

impl CallLoweringError {
    pub(crate) fn unsupported_procedure<'dae>(
        view: DaeView<'dae>,
        id: FunctionId<'dae>,
        provenance: Span,
    ) -> Self {
        let Some(function) = view.function(id) else {
            return solve::SolveProgramConstructionError::WireMismatch.into();
        };
        match function.external() {
            Some(external) => Self::unsupported_external(function.name(), external, provenance),
            None => Self::UnsupportedProcedure {
                function: function.name().to_string(),
                provenance,
            },
        }
    }

    pub(crate) fn unsupported_external(
        function: &VarName,
        external: ExternalFunctionView<'_>,
        provenance: Span,
    ) -> Self {
        Self::UnsupportedExternal {
            language: external.language().as_str().to_owned(),
            function: function.to_string(),
            symbol: external.symbol().to_string(),
            io_interface: external.io_interface(),
            provenance,
        }
    }

    #[must_use]
    pub fn source_span(&self) -> Option<Span> {
        match self {
            Self::Construction(error) => error.source_span(),
            Self::UnsupportedProcedure { provenance, .. }
            | Self::UnsupportedExternal { provenance, .. } => Some(*provenance),
        }
    }

    pub(crate) fn into_lower_error(self, fallback: Span) -> crate::LowerError {
        let message = self.to_string();
        match self {
            // A capability the profile lacks, not a broken invariant: refused
            // where the foreign body is declared.
            Self::Construction(solve::SolveProgramConstructionError::UnadmittedPtxArithmetic {
                provenance,
            }) => crate::LowerError::unsupported(message, provenance),
            Self::Construction(_) => crate::LowerError::contract(message, fallback),
            Self::UnsupportedProcedure { provenance, .. }
            | Self::UnsupportedExternal { provenance, .. } => {
                crate::LowerError::unsupported(message, provenance)
            }
        }
    }
}

impl From<solve::SolveProgramConstructionError> for CallLoweringError {
    fn from(error: solve::SolveProgramConstructionError) -> Self {
        Self::Construction(error)
    }
}

impl std::fmt::Display for CallLoweringError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Construction(error) => std::fmt::Display::fmt(error, formatter),
            Self::UnsupportedProcedure { function, .. } => write!(
                formatter,
                "procedure `{function}` requires ordered execution unavailable in a pure Solve call"
            ),
            Self::UnsupportedExternal {
                language,
                function,
                symbol,
                io_interface,
                ..
            } => {
                write!(
                    formatter,
                    "external {language} function `{function}` calls `{symbol}`, "
                )?;
                formatter.write_str(match io_interface {
                    Some(IoInterface::WriteRealMatrix) => {
                        "which requires an ordered MAT write. Solve supports in-memory \
                         MAT v4, v6 and v7 event capture with a local label. A Boolean result requires \
                         a direct initial() write of a fixed Real matrix parameter"
                    }
                    Some(IoInterface::ReadMatrix(_)) => {
                        "which requires a runtime MAT read unavailable in Solve"
                    }
                    Some(IoInterface::ReadLine) => {
                        "which requires a numbered line read unavailable in Solve"
                    }
                    Some(IoInterface::FullPathName) => {
                        "which requires a runtime path lookup unavailable in Solve"
                    }
                    Some(IoInterface::Print) => {
                        "which requires an ordered print outside the supported terminal action"
                    }
                    Some(IoInterface::FileStatus) => {
                        "which requires a file status query unavailable in Solve"
                    }
                    Some(IoInterface::CloseFile) => {
                        "which requires an ordered file close unavailable in Solve"
                    }
                    Some(IoInterface::RemoveFile) => {
                        "which requires an ordered file removal unavailable in Solve"
                    }
                    Some(
                        IoInterface::ScanInteger
                        | IoInterface::ScanReal
                        | IoInterface::ScanIdentifier
                        | IoInterface::ScanString
                        | IoInterface::SkipWhiteSpace,
                    ) => "which requires a text scanner unavailable in Solve",
                    None => "which the Solve runtime cannot execute",
                })
            }
        }
    }
}

impl std::error::Error for CallLoweringError {}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::SourceMap;

    #[test]
    fn source_span_preserves_foreign_and_construction_provenance() {
        let mut sources = SourceMap::new();
        let source = sources.add("foreign_call.mo", "y = f(time);");
        let provenance = Span::from_offsets(source, 4, 11);
        let foreign = CallLoweringError::UnsupportedExternal {
            language: "C".into(),
            function: "f".into(),
            symbol: "sin".into(),
            io_interface: None,
            provenance,
        };
        assert_eq!(foreign.source_span(), Some(provenance));
        let construction =
            CallLoweringError::from(solve::SolveProgramConstructionError::UnknownCallOwner {
                provenance,
            });
        assert_eq!(construction.source_span(), Some(provenance));
        let source_free =
            CallLoweringError::from(solve::SolveProgramConstructionError::MissingProvenance);
        assert_eq!(source_free.source_span(), None);
    }
}
