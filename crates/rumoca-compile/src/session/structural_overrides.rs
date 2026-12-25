//! Structural parameter overrides: re-instantiate a model with parameter values
//! injected at the root, so array dimensions and conditional components
//! re-evaluate (MLS §7.2 modification semantics).
//!
//! This is the compile-API counterpart to the sim-API tunable overrides. A
//! structural parameter (`Evaluate=true`, or an Integer/Boolean that sizes an
//! array or gates a conditional component) is baked during instantiation, so it
//! cannot be changed by a runtime override — it needs a recompile. We do that
//! the sanctioned way: a *synthetic root modification* fed to the instantiator,
//! never by editing source or patching IR.

use std::sync::Arc;

use rumoca_core::{SourceMap, Span, Token};
use rumoca_ir_ast::{Expression, ModificationValue, QualifiedName, TerminalType};

use crate::session::Session;

#[derive(Debug, Clone)]
pub(super) struct StructuralOverrideSource {
    name: String,
    content: Arc<str>,
}

/// A typed structural-override value. The variant determines the literal kind so
/// dimension evaluation (Integer) and conditional activation (Boolean) accept it.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum StructuralOverride {
    Bool(bool),
    Int(i64),
    Real(f64),
}

impl StructuralOverride {
    /// Build the synthetic literal modification expression for this value.
    ///
    /// The value is a self-contained literal, so it references nothing — but
    /// flatten still requires a binding source scope to resolve against. The
    /// root scope (empty [`QualifiedName`]) is correct: the literal needs no
    /// enclosing names.
    fn to_modification(
        self,
        target: &QualifiedName,
    ) -> (ModificationValue, StructuralOverrideSource) {
        let (terminal_type, text) = match self {
            Self::Bool(value) => (TerminalType::Bool, value.to_string()),
            Self::Int(value) => (TerminalType::UnsignedInteger, value.to_string()),
            Self::Real(value) => (TerminalType::UnsignedReal, value.to_string()),
        };
        // A real (non-dummy) span: downstream runtime-metadata validation
        // requires every variable-attribute expression to carry source
        // provenance. We attribute the synthetic literal to a virtual source.
        let source_name = structural_override_source_name(target);
        let span = Span::from_offsets(
            rumoca_core::SourceId::from_source_name(&source_name),
            0,
            text.len(),
        );
        let content = Arc::<str>::from(text);
        let literal = Expression::Terminal {
            terminal_type,
            token: Token {
                text: content.clone(),
                ..Default::default()
            },
            span,
        };
        // A literal is its own symbolic source; ToDae requires the `source` form
        // for runtime-metadata provenance, and a source scope to resolve it.
        (
            ModificationValue::with_source_scope(
                literal.clone(),
                Some(literal),
                // Written before Instantiate has built any body: the root.
                Some(rumoca_ir_ast::SourceScope::Root),
                // The override stands where a modifier of the top-level
                // model would, so it has that modifier's hierarchy level
                // (MLS §8.6.2).
                1,
            ),
            StructuralOverrideSource {
                name: source_name,
                content,
            },
        )
    }
}

const STRUCTURAL_OVERRIDE_SOURCE_PREFIX: &str = "<rumoca structural override:";

fn structural_override_source_name(target: &QualifiedName) -> String {
    format!("{STRUCTURAL_OVERRIDE_SOURCE_PREFIX}{target}>")
}

/// Whether a source is a structural override's virtual source: an input of
/// the compile it was set for, though no document holds it.
pub(super) fn is_structural_override_source(name: &str) -> bool {
    name.starts_with(STRUCTURAL_OVERRIDE_SOURCE_PREFIX)
}

impl Session {
    /// Set the structural parameter overrides applied on the next compile.
    ///
    /// Each override names a parameter (`"n"`, or a dotted path like
    /// `"gear.ratio"`) and a typed value, injected as a root modification so the
    /// instantiator re-evaluates dimensions/conditionals under the new value.
    /// Replaces any previously-set overrides; pass an empty slice to clear.
    pub fn set_structural_overrides(&mut self, overrides: &[(String, StructuralOverride)]) {
        self.bump_revision();
        let prepared = overrides.iter().map(|(name, value)| {
            let target = QualifiedName::from_dotted(name);
            let (modification, source) = value.to_modification(&target);
            ((target, modification), source)
        });
        (
            self.instantiation_options.root_modifications,
            self.structural_override_sources,
        ) = prepared.unzip();
        // Structural options are semantic compile inputs but do not change the
        // source dependency fingerprint. Discard every artifact at and below
        // instantiation so a repeated compile cannot reuse the old structure.
        self.query_state.flat = Default::default();
        self.query_state.dae = Default::default();
    }

    pub(in crate::session) fn has_structural_overrides(&self) -> bool {
        !self.structural_override_sources.is_empty()
    }

    pub(in crate::session) fn register_structural_override_sources(
        &self,
        source_map: &mut SourceMap,
    ) {
        for source in &self.structural_override_sources {
            source_map.add_shared(&source.name, source.content.clone());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionConfig;

    #[test]
    fn structural_override_recompile_preserves_provenance_and_invalidates_structure() {
        let mut session = Session::new(SessionConfig::default());
        session
            .add_document(
                "input.mo",
                "model M\n  parameter Integer n = 2;\n  Real x[n];\nequation\n  der(x) = -x;\nend M;\n",
            )
            .expect("fixture should parse");

        session.set_structural_overrides(&[("n".to_string(), StructuralOverride::Int(2))]);
        let first = session
            .compile_model_strict("M")
            .expect("first structural variant should compile");
        assert_eq!(state_scalar_count(first.result()), 2);

        session.set_structural_overrides(&[("n".to_string(), StructuralOverride::Int(4))]);
        let second = session
            .compile_model_strict("M")
            .expect("second structural variant should compile");
        assert_eq!(state_scalar_count(second.result()), 4);
    }

    /// A resolution built before the overrides were set has a source map
    /// without their virtual sources, or with an earlier value's text.
    #[test]
    fn overrides_set_after_resolution_bring_their_own_sources() {
        for standard_build in [false, true] {
            let mut session = Session::new(SessionConfig::default());
            session
                .add_document(
                    "input.mo",
                    "model M\n  parameter Integer n = 3;\n  Real x[n];\nequation\n  der(x) = -x;\nend M;\n",
                )
                .expect("fixture should parse");
            if standard_build {
                session.build_resolved().expect("fixture should resolve");
            }
            assert_eq!(compiled_state_count(&mut session, &[]), 3);
            for value in [2_i64, 10] {
                let overrides = [("n".to_string(), StructuralOverride::Int(value))];
                let count = compiled_state_count(&mut session, &overrides);
                assert_eq!(i64::try_from(count), Ok(value));
                assert_eq!(mapped_override_text(&mut session), value.to_string());
            }
            assert_eq!(compiled_state_count(&mut session, &[]), 3);
        }
    }

    fn compiled_state_count(
        session: &mut Session,
        overrides: &[(String, StructuralOverride)],
    ) -> usize {
        session.set_structural_overrides(overrides);
        let compiled = session
            .compile_model_strict("M")
            .expect("every structural variant should compile");
        state_scalar_count(compiled.result())
    }

    fn mapped_override_text(session: &mut Session) -> String {
        let target = session.resolve_strict_target("M").ok();
        let target = target.expect("the fixture target should resolve");
        let map = &target.resolved.inner().source_map;
        map.get_id(&structural_override_source_name(
            &QualifiedName::from_dotted("n"),
        ))
        .and_then(|id| map.get_source(id))
        .map(|(_, text)| text.to_string())
        .expect("the override source should be mapped")
    }

    #[test]
    fn compiled_model_carries_only_the_sources_it_was_compiled_from() {
        let mut session = Session::new(SessionConfig::default());
        session
            .add_document("lib/Gain.mo", "block Gain parameter Real k = 2; end Gain;")
            .expect("fixture should parse");
        session
            .add_document(
                "lib/Unused.mo",
                "model Unused Real y; equation y = 1; end Unused;",
            )
            .expect("fixture should parse");
        session
            .add_document(
                "input.mo",
                "model M\n  parameter Integer n = 2;\n  Gain g;\n  Real x[n];\nequation\n  der(x) = -g.k * x;\nend M;\n",
            )
            .expect("fixture should parse");
        let names = |session: &mut Session| {
            let report = session.compile_model_strict("M").expect("M should compile");
            let mut names: Vec<String> = report
                .result()
                .dae
                .source_map()
                .source_ids()
                .into_keys()
                .collect();
            names.sort();
            names
        };
        assert_eq!(names(&mut session), ["input.mo", "lib/Gain.mo"]);
        // A structural override's virtual source is an input of the compile, so it's kept.
        session.set_structural_overrides(&[("n".to_string(), StructuralOverride::Int(3))]);
        assert_eq!(
            names(&mut session),
            ["<rumoca structural override:n>", "input.mo", "lib/Gain.mo"]
        );
    }

    fn state_scalar_count(result: &crate::session::CompilationResult) -> usize {
        result.dae.inspect(|view| {
            view.variables()
                .find_map(|(_, variable)| {
                    (variable.name().as_str() == "x").then(|| variable.scalar_count())
                })
                .expect("fixture state should exist")
        })
    }
}
