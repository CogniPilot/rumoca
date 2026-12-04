//! Phase-local error types for instantiation.
//!
//! Error codes: EI0xx for instantiate phase (per SPEC_0008).
//!
//! ## Error Code Allocation
//!
//! | Code | Error | MLS Reference |
//! |------|-------|---------------|
//! | EI001 | ModelNotFound | - |
//! | EI002 | InvalidModPath | §7.2 |
//! | EI003 | ModTypeMismatch | §7.2 |
//! | EI004 | StructuralParamError | §4.4.3 |
//! | EI005 | ArrayDimMismatch | §10 |
//! | EI006 | ConditionalError | §4.8 |
//! | EI007 | RedeclareError | §7.3 |
//! | EI008 | MissingInner | §5.4 |
//! | EI009 | InnerOuterTypeMismatch | §5.4 |
//! | EI010 | ConflictingInheritance | §5.6 |
//! | EI011 | ConflictingModifications | §5.6/§7.2 |
//! | EI012 | PartialClassInstantiation | §4.7 |
//! | WI013 | SynthesizedInner | §5.4 |
//! | EI014 | RedeclareNonReplaceable | §7.3 |
//! | EI015 | AutomaticInnerConflictingClass | §5.4 |
//! | EI027 | RedeclareConstraintViolation | §7.3.2 |
//! | EI028 | RedeclareFinal | §7.2.6 |
//! | EI029 | InvalidBreakName | §7.4 |
//! | EI030 | InstantiationDepthLimit | implementation limit |
//! | EI031 | InstantiationCycle | recursive class/type graph |
//! | EI032 | InvalidTypeAttribute | §4.4.4 |
//! | EI033 | MissingResolvedIdentity | compiler phase-order invariant |
//! | EI034 | TypeNotFound | type lookup |
//! | EI035 | UnsupportedFixedAttribute | §8.6 |
//! | EI036 | UnboundFinalRecordField | §12.6 |
//! | EI037 | RecordConstructorArguments | §12.6 |
//! | EI038 | MissingModifierLevel | compiler modifier-level invariant |
//! | EI098 | MissingSourceContext | compiler provenance invariant |
//!
//! Uses miette for rich diagnostic output with error codes and help text.

use miette::Diagnostic;
use rumoca_core::Span;
use rumoca_core::{
    BoxedResult, Diagnostic as CommonDiagnostic, PhaseError, error_constructor,
    miette_phase_error_to_diagnostic,
};
use thiserror::Error;

/// Type alias for instantiation results with boxed errors.
pub type InstantiateResult<T> = BoxedResult<T, InstantiateError>;

/// Non-fatal diagnostics owned by the instantiate phase.
#[derive(Debug, Clone, Error, Diagnostic)]
pub enum InstantiateWarning {
    /// MLS §5.4 permits a root-level `inner` to be synthesized for unmatched
    /// `outer` declarations. The successful construction remains visible to
    /// users as a warning rather than being reconstructed by a frontend.
    #[error(
        "outer without matching inner detected ({synthesized_inners}); synthesizing root-level inner declaration(s){detail}"
    )]
    #[diagnostic(
        code(rumoca::instantiate::WI013),
        severity(warning),
        help("MLS §5.4 permits default inner synthesis when no matching inner is present.")
    )]
    SynthesizedInner {
        synthesized_inners: String,
        /// Trailing detail appended to the message; carries any class-authored
        /// `missingInnerMessage` guidance, or empty when none was declared.
        detail: String,
        #[label("synthesized inner declaration")]
        span: Span,
    },
}

impl InstantiateWarning {
    /// Build the MLS §5.4 synthesized-inner warning.
    ///
    /// `messages` carries the `missingInnerMessage` guidance declared by the
    /// synthesized classes (empty when none declare one); the strings are
    /// surfaced verbatim so no diagnostic text is fabricated.
    #[must_use]
    pub fn synthesized_inner(names: &[String], messages: &[String], span: Span) -> Option<Self> {
        (!names.is_empty()).then(|| {
            let detail = if messages.is_empty() {
                String::new()
            } else {
                format!(": {}", messages.join(" "))
            };
            Self::SynthesizedInner {
                synthesized_inners: names.join(", "),
                detail,
                span,
            }
        })
    }
}

impl PhaseError for InstantiateWarning {
    fn to_diagnostic(&self) -> CommonDiagnostic {
        let Self::SynthesizedInner { span, .. } = self;
        miette_phase_error_to_diagnostic(self, std::slice::from_ref(span))
    }
}

/// Errors that can occur during instantiation.
#[derive(Debug, Clone, Error, Diagnostic)]
pub enum InstantiateError {
    /// Model not found.
    #[error("model `{0}` not found")]
    #[diagnostic(code(rumoca::instantiate::EI001))]
    ModelNotFound(String),

    /// Model not found with span.
    #[error("model `{name}` not found")]
    #[diagnostic(code(rumoca::instantiate::EI001))]
    ModelNotFoundWithSpan {
        name: String,
        #[label("referenced here")]
        span: Span,
    },

    /// Type not found with span.
    #[error("type `{name}` not found")]
    #[diagnostic(code(rumoca::instantiate::EI034))]
    TypeNotFound {
        name: String,
        #[label("referenced here")]
        span: Span,
    },

    /// Invalid modification path.
    #[error("invalid modification path `{path}`")]
    #[diagnostic(code(rumoca::instantiate::EI002))]
    InvalidModPath {
        path: String,
        #[label("invalid path")]
        span: Span,
    },

    /// Type mismatch in modification.
    #[error("modification type mismatch for `{path}`: expected `{expected}`, found `{found}`")]
    #[diagnostic(code(rumoca::instantiate::EI003))]
    ModTypeMismatch {
        path: String,
        expected: String,
        found: String,
        #[label("type mismatch here")]
        span: Span,
    },

    /// Cannot evaluate structural parameter.
    #[error("cannot evaluate structural parameter `{name}`: {msg}")]
    #[diagnostic(code(rumoca::instantiate::EI004))]
    StructuralParamError {
        name: String,
        msg: String,
        #[label("structural parameter")]
        span: Span,
    },

    /// Array dimension mismatch.
    #[error("array dimension mismatch for `{name}`: expected {expected}, found {found}")]
    #[diagnostic(code(rumoca::instantiate::EI005))]
    ArrayDimMismatch {
        name: String,
        expected: String,
        found: String,
        #[label("dimension mismatch")]
        span: Span,
    },

    /// Conditional component with non-parameter condition.
    #[error("conditional component `{name}` requires parameter expression")]
    #[diagnostic(code(rumoca::instantiate::EI006))]
    ConditionalError {
        name: String,
        #[label("conditional component")]
        span: Span,
    },

    /// Redeclaration error.
    #[error("redeclaration error for `{name}`: {msg}")]
    #[diagnostic(code(rumoca::instantiate::EI007))]
    RedeclareError {
        name: String,
        msg: String,
        #[label("redeclaration")]
        span: Span,
    },

    /// Redeclare non-replaceable element (MLS §7.3).
    #[error("cannot redeclare `{name}`: element is not replaceable")]
    #[diagnostic(
        code(rumoca::instantiate::EI014),
        help("MLS §7.3: only elements declared with 'replaceable' can be redeclared")
    )]
    RedeclareNonReplaceable {
        name: String,
        #[label("redeclare of non-replaceable element")]
        span: Span,
    },

    /// Redeclare violates constrainedby (MLS §7.3.2).
    #[error(
        "redeclaration of `{name}` violates constrainedby: `{new_type}` is not a subtype of `{constraint}`"
    )]
    #[diagnostic(
        code(rumoca::instantiate::EI027),
        help("MLS §7.3.2: the redeclared element must be a subtype of the constraining type")
    )]
    RedeclareConstraintViolation {
        name: String,
        new_type: String,
        constraint: String,
        #[label("constraint violation")]
        span: Span,
    },

    /// Redeclare final element (MLS §7.2.6).
    #[error("cannot redeclare `{name}`: element is declared final")]
    #[diagnostic(
        code(rumoca::instantiate::EI028),
        help("MLS §7.2.6: final elements cannot be modified or redeclared")
    )]
    RedeclareFinal {
        name: String,
        #[label("redeclare of final element")]
        span: Span,
    },

    /// Invalid break name in selective extension (MLS §7.4).
    #[error("break name `{name}` does not exist in base class `{base_class}`")]
    #[diagnostic(
        code(rumoca::instantiate::EI029),
        help("MLS §7.4: break can only reference elements that exist in the base class")
    )]
    InvalidBreakName {
        name: String,
        base_class: String,
        #[label("invalid break name")]
        span: Span,
    },

    /// Missing inner declaration for outer component (MLS §5.4).
    #[error("outer component `{name}` has no matching inner declaration")]
    #[diagnostic(
        code(rumoca::instantiate::EI008),
        help(
            "MLS §5.4: an outer element shall have a matching inner element in the enclosing scope"
        )
    )]
    MissingInner {
        name: String,
        #[label("outer component")]
        span: Span,
    },

    /// Inner/outer type mismatch (MLS §5.4).
    #[error(
        "inner/outer type mismatch for `{name}`: outer expects `{outer_type}`, inner provides `{inner_type}`"
    )]
    #[diagnostic(
        code(rumoca::instantiate::EI009),
        help("MLS §5.4: inner and outer elements must have compatible types")
    )]
    InnerOuterTypeMismatch {
        name: String,
        outer_type: String,
        inner_type: String,
        #[label("type mismatch")]
        span: Span,
    },

    /// Two or more unmatched `outer` declarations of the same name name different
    /// classes, so no unique inner can be synthesized (MLS §5.4).
    #[error(
        "cannot synthesize inner `{name}`: unmatched outer declarations name different classes `{class1}` and `{class2}`"
    )]
    #[diagnostic(
        code(rumoca::instantiate::EI015),
        help(
            "MLS §5.4: automatic inner creation requires a unique non-partial class across all same-name outer declarations lacking a matching inner"
        )
    )]
    AutomaticInnerConflictingClass {
        name: String,
        class1: String,
        class2: String,
        #[label("conflicting outer class")]
        span: Span,
    },

    /// Conflicting component definitions from multiple inheritance (MLS §5.6).
    #[error("conflicting definitions of `{name}` from `{base1}` and `{base2}`")]
    #[diagnostic(
        code(rumoca::instantiate::EI010),
        help("MLS §5.6: multiple inheritance cannot have conflicting component definitions")
    )]
    ConflictingInheritance {
        name: String,
        base1: String,
        base2: String,
        #[label("conflict here")]
        span: Span,
    },

    /// Conflicting modifications in diamond inheritance (MLS §5.6/§7.2).
    #[error(
        "conflicting modifications of `{name}` in diamond inheritance: `{base1}` sets `{value1}`, `{base2}` sets `{value2}`"
    )]
    #[diagnostic(
        code(rumoca::instantiate::EI011),
        help("MLS §5.6/§7.2: diamond inheritance with different modifications is ambiguous")
    )]
    ConflictingModifications {
        name: String,
        base1: String,
        base2: String,
        value1: String,
        value2: String,
        #[label("conflicting modification")]
        span: Span,
    },

    /// Illegal instantiation of a partial class in a non-partial model (MLS §4.7).
    #[error("cannot instantiate partial class `{class_name}` for component `{component_path}`")]
    #[diagnostic(
        code(rumoca::instantiate::EI012),
        help("MLS §4.7: partial classes cannot be instantiated in non-partial simulation models")
    )]
    PartialClassInstantiation {
        component_path: String,
        class_name: String,
        #[label("partial class instantiation")]
        span: Span,
    },

    /// Instantiation exceeded the configured implementation depth limit.
    #[error(
        "instantiation depth limit exceeded at `{path}`: depth {depth} is greater than configured limit {limit}"
    )]
    #[diagnostic(
        code(rumoca::instantiate::EI030),
        help(
            "increase SessionConfig::instantiation_depth_limit for deep acyclic models; cyclic class graphs should be fixed instead"
        )
    )]
    InstantiationDepthLimit {
        path: String,
        depth: usize,
        limit: usize,
        #[label("depth limit reached while instantiating this class")]
        span: Span,
    },

    /// Recursive class/type instantiation cycle.
    #[error("cyclic class instantiation detected: {cycle}")]
    #[diagnostic(
        code(rumoca::instantiate::EI031),
        help(
            "replace the recursive concrete component graph with an acyclic structure or an allowed reference-like representation"
        )
    )]
    InstantiationCycle {
        cycle: String,
        #[label("recursive instantiation re-enters this class")]
        span: Span,
    },

    /// Invalid predefined type attribute value.
    #[error("invalid value for type attribute `{attribute}`: {value}")]
    #[diagnostic(
        code(rumoca::instantiate::EI032),
        help("MLS §4.4.4: predefined type attributes must use values from their declared type")
    )]
    InvalidTypeAttribute {
        attribute: String,
        value: String,
        #[label("invalid attribute value")]
        span: Span,
    },

    /// A supplied fixed attribute cannot be represented without losing initial constraints.
    #[error("unsupported `fixed` attribute: {value}")]
    #[diagnostic(
        code(rumoca::instantiate::EI035),
        help(
            "MLS §4.8: a `fixed` modifier must evaluate to a decidable Boolean scalar or a Boolean array of the component's dimensions; the supplied initialization constraint cannot be discarded"
        )
    )]
    UnsupportedFixedAttribute {
        value: String,
        #[label("fixed attribute could not be represented")]
        span: Span,
    },

    /// A record constructor call that binds a `final` field, by position or
    /// by name, which this compiler would bind to the wrong field.
    #[error("record constructor `{record}` cannot be bound here: {reason}")]
    #[diagnostic(
        code(rumoca::instantiate::EI036),
        help(
            "MLS 3.7 §12.6: a record component that does not allow a modification (a `final` one) is not an input of the record's constructor; give the other fields by name"
        )
    )]
    UnboundFinalRecordField {
        record: String,
        reason: String,
        #[label("constructor call binding a final record field")]
        span: Span,
    },

    /// A record constructor call whose arguments do not match the record's
    /// inputs (more positional arguments than inputs, a positional argument after a
    /// named one, an input given twice, or a name that is no input).
    #[error("record constructor `{record}`: {reason}")]
    #[diagnostic(
        code(rumoca::instantiate::EI037),
        help(
            "MLS 3.7 §12.6: a record constructor takes the record's components as inputs, in declaration order, inherited ones first; positional arguments come before named ones"
        )
    )]
    RecordConstructorArguments {
        record: String,
        reason: String,
        #[label("record constructor call")]
        span: Span,
    },

    /// Resolve did not attach an exact declaration identity required by Instantiation.
    #[error("component `{name}` is missing its resolved declaration identity")]
    #[diagnostic(code(rumoca::instantiate::EI033))]
    MissingResolvedIdentity {
        name: String,
        #[label("unresolved component reached instantiation")]
        span: Span,
    },

    /// A modifier reached a component without the model component hierarchy
    /// level it was written on. Every modifier is stamped with that level when
    /// it enters the modification environment, so this names an insertion path
    /// that did not stamp it rather than a defect of the model.
    #[error("the `{attribute}` of `{name}` comes from a modifier with no recorded hierarchy level")]
    #[diagnostic(
        code(rumoca::instantiate::EI038),
        help(
            "this is a compiler defect, not a model error: the confidence of a start value (MLS §8.6.2) needs the level every modifier was written on"
        )
    )]
    MissingModifierLevel {
        name: String,
        attribute: String,
        #[label("modified component")]
        span: Span,
    },

    /// Required source provenance was missing from instantiation metadata.
    #[error("missing source context: {reason}")]
    #[diagnostic(code(rumoca::instantiate::EI098))]
    MissingSourceContext { reason: String },
}

impl InstantiateError {
    // Constructor methods using the error_constructor! macro
    error_constructor!(
        model_not_found_with_span,
        ModelNotFoundWithSpan { name: String }
    );
    error_constructor!(type_not_found, TypeNotFound { name: String });
    error_constructor!(
        record_constructor_arguments,
        RecordConstructorArguments {
            record: String,
            reason: String
        }
    );
    error_constructor!(
        unbound_final_record_field,
        UnboundFinalRecordField {
            record: String,
            reason: String
        }
    );
    error_constructor!(invalid_mod_path, InvalidModPath { path: String });
    error_constructor!(
        missing_modifier_level,
        MissingModifierLevel {
            name: String,
            attribute: String
        }
    );
    error_constructor!(
        mod_type_mismatch,
        ModTypeMismatch {
            path: String,
            expected: String,
            found: String
        }
    );
    error_constructor!(
        structural_param_error,
        StructuralParamError {
            name: String,
            msg: String
        }
    );
    error_constructor!(
        array_dim_mismatch,
        ArrayDimMismatch {
            name: String,
            expected: String,
            found: String
        }
    );
    error_constructor!(conditional_error, ConditionalError { name: String });
    error_constructor!(
        redeclare_error,
        RedeclareError {
            name: String,
            msg: String
        }
    );
    error_constructor!(
        redeclare_non_replaceable,
        RedeclareNonReplaceable { name: String }
    );
    error_constructor!(
        redeclare_constraint_violation,
        RedeclareConstraintViolation {
            name: String,
            new_type: String,
            constraint: String
        }
    );
    error_constructor!(redeclare_final, RedeclareFinal { name: String });
    error_constructor!(
        invalid_break_name,
        InvalidBreakName {
            name: String,
            base_class: String
        }
    );
    error_constructor!(missing_inner, MissingInner { name: String });
    error_constructor!(
        inner_outer_type_mismatch,
        InnerOuterTypeMismatch {
            name: String,
            outer_type: String,
            inner_type: String
        }
    );
    error_constructor!(
        automatic_inner_conflicting_class,
        AutomaticInnerConflictingClass {
            name: String,
            class1: String,
            class2: String
        }
    );
    error_constructor!(
        conflicting_inheritance,
        ConflictingInheritance {
            name: String,
            base1: String,
            base2: String
        }
    );
    error_constructor!(
        conflicting_modifications,
        ConflictingModifications {
            name: String,
            base1: String,
            base2: String,
            value1: String,
            value2: String
        }
    );
    error_constructor!(
        partial_class_instantiation,
        PartialClassInstantiation {
            component_path: String,
            class_name: String
        }
    );
    error_constructor!(instantiation_cycle, InstantiationCycle { cycle: String });
    error_constructor!(
        missing_resolved_identity,
        MissingResolvedIdentity { name: String }
    );

    pub fn instantiation_depth_limit(
        path: impl Into<String>,
        depth: usize,
        limit: usize,
        span: Span,
    ) -> Self {
        Self::InstantiationDepthLimit {
            path: path.into(),
            depth,
            limit,
            span,
        }
    }

    pub fn missing_source_context(reason: impl Into<String>) -> Self {
        Self::MissingSourceContext {
            reason: reason.into(),
        }
    }
}

impl PhaseError for InstantiateError {
    fn to_diagnostic(&self) -> CommonDiagnostic {
        let source_spans = match self {
            Self::ModelNotFoundWithSpan { span, .. }
            | Self::TypeNotFound { span, .. }
            | Self::InvalidModPath { span, .. }
            | Self::ModTypeMismatch { span, .. }
            | Self::StructuralParamError { span, .. }
            | Self::ArrayDimMismatch { span, .. }
            | Self::ConditionalError { span, .. }
            | Self::RedeclareError { span, .. }
            | Self::RedeclareNonReplaceable { span, .. }
            | Self::RedeclareConstraintViolation { span, .. }
            | Self::RedeclareFinal { span, .. }
            | Self::InvalidBreakName { span, .. }
            | Self::MissingInner { span, .. }
            | Self::InnerOuterTypeMismatch { span, .. }
            | Self::AutomaticInnerConflictingClass { span, .. }
            | Self::ConflictingInheritance { span, .. }
            | Self::ConflictingModifications { span, .. }
            | Self::PartialClassInstantiation { span, .. }
            | Self::InstantiationDepthLimit { span, .. }
            | Self::InstantiationCycle { span, .. }
            | Self::InvalidTypeAttribute { span, .. }
            | Self::UnsupportedFixedAttribute { span, .. }
            | Self::UnboundFinalRecordField { span, .. }
            | Self::RecordConstructorArguments { span, .. }
            | Self::MissingResolvedIdentity { span, .. }
            | Self::MissingModifierLevel { span, .. } => std::slice::from_ref(span),
            Self::ModelNotFound(_) | Self::MissingSourceContext { .. } => &[],
        };
        miette_phase_error_to_diagnostic(self, source_spans)
    }
}

/// Outcome of model instantiation.
///
/// Separates "needs inner declarations" from "actual compilation error"
/// to correctly handle partial models per MLS §5.4.
///
/// MLS §5.4: Models with `outer` components need matching `inner` declarations
/// from an enclosing scope. These are not failures - they're models designed
/// to be used within systems that provide the inner declarations.
#[derive(Debug)]
pub enum InstantiationOutcome {
    /// Model instantiated successfully.
    Success(rumoca_ir_ast::InstanceOverlay),

    /// Model has `outer` components without matching `inner` declarations.
    /// These models need to be used within an enclosing system that provides
    /// the inner declarations. Not a failure - just needs inner declarations.
    NeedsInner {
        /// Names of outer components that need inner declarations.
        missing_inners: Vec<String>,
        /// Source spans for each missing outer component declaration.
        missing_spans: Vec<Span>,
        /// Partial instantiation result (may still be useful for analysis).
        partial_overlay: rumoca_ir_ast::InstanceOverlay,
    },

    /// Actual instantiation error (not context-dependent).
    Error(Box<InstantiateError>),
}

impl InstantiationOutcome {
    /// Returns true if this is an actual error (not context-dependent).
    pub fn is_error(&self) -> bool {
        matches!(self, Self::Error(_))
    }

    /// Get the overlay if successful or partially instantiated.
    pub fn overlay(&self) -> Option<&rumoca_ir_ast::InstanceOverlay> {
        match self {
            Self::Success(o) => Some(o),
            Self::NeedsInner {
                partial_overlay, ..
            } => Some(partial_overlay),
            Self::Error(_) => None,
        }
    }

    /// Convert to Result, treating NeedsInner as an error for compatibility.
    /// Use this when you need the old behavior of treating missing inners as errors.
    pub fn into_result(self) -> InstantiateResult<rumoca_ir_ast::InstanceOverlay> {
        match self {
            Self::Success(overlay) => Ok(overlay),
            Self::NeedsInner {
                missing_inners,
                missing_spans,
                ..
            } => {
                let names = missing_inners.join(", ");
                let Some(span) = missing_spans.first().copied() else {
                    return Err(Box::new(InstantiateError::missing_source_context(
                        "a missing outer declaration had no source span",
                    )));
                };
                Err(Box::new(InstantiateError::MissingInner {
                    name: names,
                    span,
                }))
            }
            Self::Error(e) => Err(e),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceId, Span};

    #[test]
    fn test_model_not_found_error() {
        let err = InstantiateError::ModelNotFound("TestModel".to_string());
        assert_eq!(format!("{err}"), "model `TestModel` not found");
    }

    #[test]
    fn test_model_not_found_with_span() {
        let span = Span::from_offsets(
            SourceId::from_source_name("phase_instantiate_errors_source_0.mo"),
            10,
            20,
        );
        let err = InstantiateError::model_not_found_with_span("TestModel", span);
        assert_eq!(format!("{err}"), "model `TestModel` not found");

        use miette::Diagnostic;
        let code = err.code().map(|c| c.to_string());
        assert_eq!(code, Some("rumoca::instantiate::EI001".to_string()));
    }

    #[test]
    fn test_conflicting_inheritance_with_help() {
        let span = Span::from_offsets(
            SourceId::from_source_name("phase_instantiate_errors_source_0.mo"),
            0,
            10,
        );
        let err = InstantiateError::conflicting_inheritance("x", "Base1", "Base2", span);

        use miette::Diagnostic;
        let help = err.help().map(|h| h.to_string());
        assert!(help.is_some());
        assert!(help.unwrap().contains("MLS §5.6"));
    }

    #[test]
    fn phase_error_preserves_source_identity_and_help() {
        let span = Span::from_offsets(
            SourceId::from_source_name("phase_instantiate_phase_error.mo"),
            7,
            13,
        );
        let error =
            InstantiateError::redeclare_constraint_violation("Medium", "Bad", "Interface", span);
        let diagnostic = error.to_diagnostic();

        assert_eq!(diagnostic.code.as_deref(), Some("EI027"));
        assert_eq!(diagnostic.labels[0].span, span);
        assert!(
            diagnostic
                .notes
                .iter()
                .any(|note| note.contains("MLS §7.3.2"))
        );
    }

    #[test]
    fn synthesized_inner_warning_is_phase_owned_and_source_backed() {
        let span = Span::from_offsets(
            SourceId::from_source_name("phase_instantiate_synthesized_inner.mo"),
            3,
            9,
        );
        let warning = InstantiateWarning::synthesized_inner(&["world".to_owned()], &[], span)
            .expect("non-empty synthesis set produces a warning");
        let diagnostic = warning.to_diagnostic();

        assert_eq!(diagnostic.code.as_deref(), Some("WI013"));
        assert_eq!(diagnostic.labels[0].span, span);
        assert_eq!(
            diagnostic.severity,
            rumoca_core::DiagnosticSeverity::Warning
        );
        assert!(InstantiateWarning::synthesized_inner(&[], &[], span).is_none());

        let with_message = InstantiateWarning::synthesized_inner(
            &["world".to_owned()],
            &["A default world component will be used.".to_owned()],
            span,
        )
        .expect("non-empty synthesis set produces a warning");
        assert!(
            with_message
                .to_diagnostic()
                .message
                .contains("A default world component will be used."),
            "declared missingInnerMessage guidance must reach the diagnostic"
        );
    }
}
