//! The model component hierarchy level a component's `start` and binding were
//! written on (MLS 3.7 §8.6.2, "Start Value Recommended Priority").
//!
//! The top-level model is level 1 and each component level below it is one
//! more. Whoever wrote a value decides its level: a modifier from an enclosing
//! class brings the level it was built with, the component's own declaration
//! writes on the component's own level, and the type of the component is on no
//! level at all. A modifier always has a level, because none can be built
//! without one.

use rumoca_ir_ast as ast;

use crate::ExtractedAttributes;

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
    /// A modifier from an enclosing class, on the level it was written on.
    Modifier(u32),
}

/// Who wrote a component's binding (MLS §8.6.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BindingSource {
    /// The component's own declaration, on the component's own level.
    Declaration,
    /// A modifier from an enclosing class, on the level it was written on.
    Modifier(u32),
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
    pub(crate) fn of(attrs: &ExtractedAttributes, binding: Option<&ast::Expression>) -> Self {
        Self {
            start: attrs.start.is_some().then_some(attrs.start_source),
            binding: binding.is_some().then_some(
                attrs
                    .binding_modifier_level
                    .map_or(BindingSource::Declaration, BindingSource::Modifier),
            ),
        }
    }
}

/// The model component hierarchy level a component's start and binding were
/// written on (MLS §8.6.2).
///
/// A component declared by the class on level i has a path of i names, so what
/// its own declaration writes is on the level its path length gives. A modifier
/// brings the level it was written on.
pub(crate) fn written_levels(
    qualified_name: &ast::QualifiedName,
    written: WrittenValues,
) -> (Option<rumoca_core::StartOrigin>, Option<u32>) {
    let own_level = u32::try_from(qualified_name.parts.len()).unwrap_or(u32::MAX);
    let start_origin = match written.start {
        None | Some(StartSource::Unwritten) => None,
        Some(StartSource::Type) => Some(rumoca_core::StartOrigin::Type),
        Some(StartSource::Declaration) => Some(rumoca_core::StartOrigin::Level(own_level)),
        Some(StartSource::Modifier(level)) => Some(rumoca_core::StartOrigin::Level(level)),
    };
    let binding_level = written.binding.map(|binding| match binding {
        BindingSource::Declaration => own_level,
        BindingSource::Modifier(level) => level,
    });
    (start_origin, binding_level)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// MLS 3.7 §8.6.2: what a component's own declaration writes is on the level
    /// its path length gives, and a modifier brings the level it was written on.
    #[test]
    fn a_start_and_a_binding_have_the_level_they_were_written_on() {
        let name = ast::QualifiedName::from_dotted("tank.medium.T");
        let levels = |start, binding| written_levels(&name, WrittenValues { start, binding });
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
                Some(StartSource::Modifier(1)),
                Some(BindingSource::Modifier(2))
            ),
            (Some(rumoca_core::StartOrigin::Level(1)), Some(2))
        );
        assert_eq!(
            levels(Some(StartSource::Type), None),
            (Some(rumoca_core::StartOrigin::Type), None)
        );
    }
}
