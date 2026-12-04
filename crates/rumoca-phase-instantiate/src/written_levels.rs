//! The model component hierarchy level a component's `start` and binding were
//! written on (MLS 3.7 §8.6.2, "Start Value Recommended Priority").
//!
//! The top-level model is level 1 and each component level below it is one
//! more. Whoever wrote a value decides its level: a modifier from an enclosing
//! class brings the level recorded for it when it entered the modification
//! environment, the component's own declaration writes on the component's own
//! level, and the type of the component is on no level at all.

use rumoca_core::Span;
use rumoca_ir_ast as ast;

use crate::{ExtractedAttributes, InstantiateError, InstantiateResult};

/// Who wrote a component's `start`, which decides the level it counts as set on
/// (MLS §8.6.2).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum StartSource {
    /// Nothing writes one: the attribute is absent or holds only a default.
    #[default]
    Unwritten,
    /// Only the type of the component, which is on no level of the hierarchy.
    Type,
    /// The component's own declaration, on the component's own level.
    Declaration,
    /// A modifier from an enclosing class, on the level recorded for it.
    Modifier(Option<u32>),
}

/// What a component's declaration and its modifiers write, as far as the level
/// it was written on matters (MLS §8.6.2).
pub(crate) struct WrittenValues {
    /// Who wrote the start, when the component has one.
    pub(crate) start: Option<StartSource>,
    /// Who wrote the binding, when the component has one.
    pub(crate) binding: Option<BindingSource>,
}

impl WrittenValues {
    /// What one component ended up with after its modifiers and its own
    /// declaration were merged.
    pub(crate) fn of(
        attrs: &ExtractedAttributes,
        binding: Option<&ast::Expression>,
        binding_from_modification: bool,
    ) -> Self {
        Self {
            start: attrs.start.is_some().then_some(attrs.start_source),
            binding: binding.is_some().then_some(if binding_from_modification {
                BindingSource::Modifier(attrs.binding_modifier_level)
            } else {
                BindingSource::Declaration
            }),
        }
    }
}

/// Who wrote a component's binding (MLS §8.6.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BindingSource {
    /// The component's own declaration, on the component's own level.
    Declaration,
    /// A modifier from an enclosing class, on the level recorded for it.
    Modifier(Option<u32>),
}

/// The model component hierarchy level a component's start and binding were
/// written on (MLS §8.6.2).
///
/// A component declared by the class on level i has a path of i names, so what
/// its own declaration writes is on the level its path length gives. A modifier
/// brings the level it was recorded with when it entered the modification
/// environment. One without a level is refused (EI038): it names an insertion
/// path that did not record it, and guessing a level there would hide that.
pub(crate) fn written_levels(
    qualified_name: &ast::QualifiedName,
    span: Span,
    written: WrittenValues,
) -> InstantiateResult<(Option<rumoca_core::StartOrigin>, Option<u32>)> {
    let own_level = u32::try_from(qualified_name.parts.len()).unwrap_or(u32::MAX);
    let recorded = |level: Option<u32>, attribute: &str| {
        level.ok_or_else(|| {
            Box::new(InstantiateError::missing_modifier_level(
                qualified_name.to_flat_string(),
                attribute,
                span,
            ))
        })
    };
    let start_origin = match written.start {
        None | Some(StartSource::Unwritten) => None,
        Some(StartSource::Type) => Some(rumoca_core::StartOrigin::Type),
        Some(StartSource::Declaration) => Some(rumoca_core::StartOrigin::Level(own_level)),
        Some(StartSource::Modifier(level)) => {
            Some(rumoca_core::StartOrigin::Level(recorded(level, "start")?))
        }
    };
    let binding_level = match written.binding {
        None => None,
        Some(BindingSource::Declaration) => Some(own_level),
        Some(BindingSource::Modifier(level)) => Some(recorded(level, "binding")?),
    };
    Ok((start_origin, binding_level))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn span() -> Span {
        Span::from_offsets(rumoca_core::SourceId::from_source_name("levels.mo"), 0, 1)
    }

    /// MLS 3.7 §8.6.2: what a component's own declaration writes is on the level
    /// its path length gives, and a modifier brings the level recorded for it.
    #[test]
    fn a_start_and_a_binding_have_the_level_they_were_written_on() {
        let name = ast::QualifiedName::from_dotted("tank.medium.T");
        let levels = |start, binding| {
            written_levels(&name, span(), WrittenValues { start, binding }).unwrap()
        };
        assert_eq!(levels(None, None), (None, None));
        assert_eq!(levels(Some(StartSource::Unwritten), None), (None, None));
        assert_eq!(
            levels(
                Some(StartSource::Declaration),
                Some(BindingSource::Declaration)
            ),
            (Some(rumoca_core::StartOrigin::Level(3)), Some(3))
        );
        assert_eq!(
            levels(
                Some(StartSource::Modifier(Some(1))),
                Some(BindingSource::Modifier(Some(2)))
            ),
            (Some(rumoca_core::StartOrigin::Level(1)), Some(2))
        );
        assert_eq!(
            levels(Some(StartSource::Type), None),
            (Some(rumoca_core::StartOrigin::Type), None)
        );
    }

    /// A modifier that reached a component without its level names an insertion
    /// path that did not record it. No level is guessed for it: EI038.
    #[test]
    fn a_modifier_without_a_recorded_level_is_refused() {
        let name = ast::QualifiedName::from_dotted("tank.medium.T");
        for (written, attribute) in [
            (
                WrittenValues {
                    start: Some(StartSource::Modifier(None)),
                    binding: None,
                },
                "start",
            ),
            (
                WrittenValues {
                    start: None,
                    binding: Some(BindingSource::Modifier(None)),
                },
                "binding",
            ),
        ] {
            let error = written_levels(&name, span(), written).unwrap_err();
            let InstantiateError::MissingModifierLevel {
                name: refused,
                attribute: refused_attribute,
                ..
            } = *error
            else {
                panic!("expected EI038, got {error:?}");
            };
            assert_eq!(
                (refused.as_str(), refused_attribute.as_str()),
                ("tank.medium.T", attribute)
            );
        }
    }
}
