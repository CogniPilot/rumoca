//! Typed, provenance-bearing failures for Flat-to-DAE construction.

use miette::Diagnostic;
use rumoca_core::{
    BoxedResult, Diagnostic as CommonDiagnostic, PhaseError, Span, miette_phase_error_to_diagnostic,
};
use rumoca_ir_dae as dae;
use thiserror::Error;

use crate::balance::{BalanceBreakdown, BalanceDetail};

pub type ToDaeResult<T> = BoxedResult<T, ToDaeError>;

#[derive(Debug, Clone, Error, Diagnostic)]
pub enum ToDaeError {
    #[error(
        "unbalanced model: {equations} equations, {unknowns} unknowns (balance = {balance}); {detail}"
    )]
    #[diagnostic(
        code(rumoca::todae::ED001),
        help("MLS §4.9 requires a balanced non-partial model; breakdown: {detail}")
    )]
    Unbalanced {
        equations: usize,
        unknowns: usize,
        balance: i64,
        detail: BalanceBreakdown,
    },

    #[error("internal ToDAE error: {detail}")]
    #[diagnostic(code(rumoca::todae::ED003))]
    Internal { detail: String },

    #[error("reinit() can only be applied to state variables: {name} is not a state")]
    #[diagnostic(
        code(rumoca::todae::ED004),
        help("MLS §8.3.6 requires the first reinit argument to have a constructor-proven StateId")
    )]
    ReinitNonState {
        name: String,
        #[label("reinit applied to non-state variable here")]
        span: Span,
    },

    #[error("`{name}` is an input of the simulated model, but the model defines it")]
    #[diagnostic(
        code(rumoca::todae::ED025),
        help(
            "an input of the simulated model receives its value from outside the model, so no equation or assignment of the model may define it; bind it where the model is used, or declare it without `input` (a redeclaration keeps the original declaration's `input`)"
        )
    )]
    InputDefinedByModel {
        name: String,
        #[label("defines the input here")]
        span: Span,
    },

    #[error("Flat semantic owner is missing source provenance: {owner}")]
    #[diagnostic(
        code(rumoca::todae::ED007),
        help(
            "every declaration, expression, subscript, and semantic owner must retain a source-backed span"
        )
    )]
    MissingProvenance { owner: String },

    #[error("Flat semantic identity is missing: {identity}")]
    #[diagnostic(
        code(rumoca::todae::ED021),
        help("Flat IR must carry exact predefined identities across its phase boundary")
    )]
    MissingSemanticIdentity { identity: String },

    #[error("invalid Appendix B discrete solved form: {detail}")]
    #[diagnostic(
        code(rumoca::todae::ED010),
        help(
            "discrete-valued equations must be explicit assignments with an acyclic current-value dependency order"
        )
    )]
    DiscreteSolvedFormViolation {
        detail: String,
        #[label("invalid discrete solved-form equation")]
        span: Span,
    },

    #[error("unresolved Flat reference `{name}`")]
    #[diagnostic(
        code(rumoca::todae::ED008),
        help("Flat IR must carry a declared, fully resolved coordinate identity")
    )]
    UnresolvedReference {
        name: String,
        #[label("undefined reference used here")]
        span: Span,
    },

    #[error("unsupported {section} algorithm in canonical DAE: {origin}")]
    #[diagnostic(
        code(rumoca::todae::ED013),
        help(
            "the statement must be lowered to a supported declarative owner before DAE construction"
        )
    )]
    UnsupportedAlgorithm {
        section: String,
        origin: String,
        #[label("unsupported algorithm owner")]
        span: Span,
    },

    #[error("unsupported runtime operator `{operator}`: {detail}")]
    #[diagnostic(
        code(rumoca::todae::ED018),
        help("Rumoca rejects runtime semantics that are not represented by a checked DAE owner")
    )]
    UnsupportedRuntimeOperator {
        operator: String,
        detail: String,
        #[label("unsupported runtime operator")]
        span: Span,
    },

    #[error("unresolved clock schedule for `{owner}`: {detail}")]
    #[diagnostic(
        code(rumoca::todae::ED009),
        help(
            "SPEC_0022 §4.16.1: a Clock coordinate must resolve to a static schedule through `Clock(period)`, `Clock(intervalCounter, resolution)`, an alias, or a sub/super/shift/back-sample composition of one"
        )
    )]
    UnresolvedClockSchedule {
        owner: String,
        detail: String,
        #[label("clock constructor without a static schedule")]
        span: Span,
    },

    #[error("unsupported Flat semantic owner `{feature}`: {detail}")]
    #[diagnostic(
        code(rumoca::todae::ED019),
        help(
            "this construct is rejected before simulation until its checked DAE representation is implemented"
        )
    )]
    UnsupportedFlatSemantics {
        feature: String,
        detail: String,
        #[label("unsupported semantic owner")]
        span: Span,
    },

    #[error("function value is used or returned uninitialized: {detail}")]
    #[diagnostic(
        code(rumoca::todae::ED022),
        help(
            "MLS 3.7 §12.4.4: it is an error to use or return an uninitialized variable; assign the value or give its type a default"
        )
    )]
    UninitializedFunctionValue {
        detail: String,
        #[label("never assigned and without a default")]
        span: Span,
    },

    #[error("discrete-valued definition is not a discrete-time expression: {detail}")]
    #[diagnostic(
        code(rumoca::todae::ED023),
        help(
            "MLS 3.7 §3.8.5: a Boolean, Integer, String, or enumeration variable changes only at events; define it from relations, pre(), sample(), or other discrete-time expressions, or inside a when-clause"
        )
    )]
    ContinuousDiscreteDefinition {
        detail: String,
        #[label("continuous-time definition of a discrete-valued variable")]
        span: Span,
    },

    #[error("declared discrete Real `{name}` has no when-clause owner")]
    #[diagnostic(
        code(rumoca::todae::ED024),
        help("MLS 3.7 §4.5.3: assign a declared discrete Real in a when-clause")
    )]
    DiscreteRealWithoutWhen {
        name: String,
        #[label("discrete Real declared without a when owner")]
        span: Span,
    },

    #[error("canonical DAE construction rejected an invalid operation: {source}")]
    #[diagnostic(
        code(rumoca::todae::ED020),
        help("the checked DAE constructor rejected this operation at its semantic owner")
    )]
    Construction {
        source: dae::DaeConstructionError,
        #[label("invalid DAE operation")]
        span: Span,
    },
}

impl ToDaeError {
    pub fn unbalanced_from_detail(detail: BalanceDetail) -> Self {
        let (equations, unknowns) = detail.equations_unknowns();
        let balance = detail.balance();
        Self::Unbalanced {
            equations,
            unknowns,
            balance,
            detail: detail.into(),
        }
    }

    pub fn balance_detail(&self) -> Option<&BalanceDetail> {
        match self {
            Self::Unbalanced { detail, .. } => Some(detail),
            _ => None,
        }
    }

    pub fn internal(detail: impl Into<String>) -> Self {
        Self::Internal {
            detail: detail.into(),
        }
    }

    pub fn unresolved_reference(name: impl Into<String>, span: Span) -> Self {
        Self::UnresolvedReference {
            name: name.into(),
            span,
        }
    }

    pub fn input_defined_by_model(name: impl Into<String>, span: Span) -> Self {
        Self::InputDefinedByModel {
            name: name.into(),
            span,
        }
    }

    pub fn reinit_non_state(name: impl Into<String>, span: Span) -> Self {
        Self::ReinitNonState {
            name: name.into(),
            span,
        }
    }

    pub fn discrete_solved_form_violation(detail: impl Into<String>, span: Span) -> Self {
        Self::DiscreteSolvedFormViolation {
            detail: detail.into(),
            span,
        }
    }

    pub fn unsupported_algorithm(
        section: impl Into<String>,
        origin: impl Into<String>,
        span: Span,
    ) -> Self {
        Self::UnsupportedAlgorithm {
            section: section.into(),
            origin: origin.into(),
            span,
        }
    }

    pub fn unsupported_runtime_operator(
        operator: impl Into<String>,
        detail: impl Into<String>,
        span: Span,
    ) -> Self {
        Self::UnsupportedRuntimeOperator {
            operator: operator.into(),
            detail: detail.into(),
            span,
        }
    }

    pub fn unsupported_flat(
        feature: impl Into<String>,
        detail: impl Into<String>,
        span: Span,
    ) -> Self {
        Self::UnsupportedFlatSemantics {
            feature: feature.into(),
            detail: detail.into(),
            span,
        }
    }

    /// Name the function whose body raised this refusal, unless its detail
    /// already does (SPEC_0008: every refusal carries its provenance).
    #[must_use]
    pub fn within_function(self, function: &str) -> Self {
        match self {
            Self::UnsupportedFlatSemantics {
                feature,
                detail,
                span,
            } if !detail.contains(function) => Self::UnsupportedFlatSemantics {
                feature,
                detail: format!("in function `{function}`: {detail}"),
                span,
            },
            other => other,
        }
    }

    /// SPEC_0022 §4.16.1 attributes every clock coordinate that reaches DAE
    /// construction without a static schedule to its own code, `ED009`, so the
    /// clock constructor stays the first owner of the failure instead of the
    /// generic unsupported-semantics bucket.
    pub fn unresolved_clock_schedule(
        owner: impl Into<String>,
        detail: impl Into<String>,
        span: Span,
    ) -> Self {
        Self::UnresolvedClockSchedule {
            owner: owner.into(),
            detail: detail.into(),
            span,
        }
    }

    pub fn source_span(&self) -> Option<Span> {
        self.diagnostic_source_spans().first().copied()
    }

    fn diagnostic_source_spans(&self) -> &[Span] {
        match self {
            Self::UnresolvedReference { span, .. }
            | Self::ReinitNonState { span, .. }
            | Self::InputDefinedByModel { span, .. }
            | Self::DiscreteSolvedFormViolation { span, .. }
            | Self::UnsupportedAlgorithm { span, .. }
            | Self::UnsupportedRuntimeOperator { span, .. }
            | Self::UnresolvedClockSchedule { span, .. }
            | Self::UnsupportedFlatSemantics { span, .. }
            | Self::UninitializedFunctionValue { span, .. }
            | Self::ContinuousDiscreteDefinition { span, .. }
            | Self::DiscreteRealWithoutWhen { span, .. }
            | Self::Construction { span, .. } => std::slice::from_ref(span),
            Self::Unbalanced { .. }
            | Self::Internal { .. }
            | Self::MissingProvenance { .. }
            | Self::MissingSemanticIdentity { .. } => &[],
        }
    }
}

impl From<dae::DaeConstructionError> for ToDaeError {
    fn from(source: dae::DaeConstructionError) -> Self {
        if let dae::DaeConstructionError::UnissuedDiscreteDependency {
            target,
            dependency,
            span,
        } = source
        {
            return Self::discrete_solved_form_violation(
                format!(
                    "target identity {target} reads discrete-value identity {dependency} before \
                     its semantic owner"
                ),
                span,
            );
        }
        if let dae::DaeConstructionError::NonStaticDiscontinuity { operator, span } = source {
            return Self::unsupported_runtime_operator(
                operator,
                "dynamic quotient semantics require a checked discontinuity owner",
                span,
            );
        }
        if let dae::DaeConstructionError::UndefinedBuiltinDomain { operator, span } = source {
            return Self::unsupported_runtime_operator(
                operator,
                "the quotient must have a finite result and a nonzero divisor",
                span,
            );
        }
        match source.source_span() {
            Some(span) if !span.is_dummy() => Self::Construction { source, span },
            _ => Self::internal(source.to_string()),
        }
    }
}

impl PhaseError for ToDaeError {
    fn to_diagnostic(&self) -> CommonDiagnostic {
        miette_phase_error_to_diagnostic(self, self.diagnostic_source_spans())
    }
}
