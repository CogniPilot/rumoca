//! Conservative homogeneity gate for compact component-array instantiation.
//!
//! SPEC_0032 §1: an array of structured components may keep a compact family
//! owner only when every domain point produces the *same* scalar element
//! declaration, so the remaining points can be derived from a single
//! instantiated template by reindexing paths.
//!
//! The question this module answers is deliberately scoped to
//! `prepare_element_declaration`, which is the only place a domain point can
//! change the element declaration. Its three inputs are the array component's
//! `start`, the resolved `original_binding` (which already folds in the
//! enclosing `ctx.mod_env()` entry for this component), and the component's own
//! non-`each` `modifications` — and the checks below are the negation of each,
//! in the same order. A modifier that never reaches
//! `prepare_element_declaration` cannot make the elements differ, so the gate
//! does not consult the modification environment beyond `original_binding`.
//!
//! The gate is one-sided: it refuses some arrays whose elements are provably
//! index-independent (any non-`each` nested class modification, for instance),
//! because it asks "would a per-element rewrite fire?" rather than "would the
//! rewritten declarations differ?". Refusing costs performance; accepting a
//! genuinely per-element array would produce a wrong model, so the bias is
//! intentional.

use super::modifier_shape::ModifierShape;
use rumoca_ir_ast as ast;

/// Whether an array component's elements are index-independent.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum HomogeneityVerdict {
    /// Every domain point has the same declaration; one template suffices.
    Compact,
    /// At least one per-element rewrite applies; keep scalar expansion. The
    /// payload is a stable reason string for tracing.
    Scalar(&'static str),
}

/// Everything the gate needs to decide whether elements are index-independent.
pub(super) struct HomogeneityInput<'a> {
    pub(super) comp: &'a ast::Component,
    /// The array-level binding that `index_binding_for_element` would index.
    pub(super) original_binding: Option<&'a ast::Expression>,
    /// The shape class of every non-`each` modifier, the same result the
    /// expansion distributes and refuses by (MLS §7.2.5).
    pub(super) modifier_shapes: &'a [(String, ModifierShape)],
}

/// Decide whether an array component can be instantiated from one template.
pub(super) fn component_array_homogeneity(input: &HomogeneityInput<'_>) -> HomogeneityVerdict {
    if input.original_binding.is_some() {
        return HomogeneityVerdict::Scalar("array binding");
    }
    if !start_is_index_independent(input.comp) {
        return HomogeneityVerdict::Scalar("indexed start attribute");
    }
    modifications_are_index_independent(input)
}

/// MLS §7.2.5: an `each` (or absent) start attribute applies unchanged to every
/// element; anything else is indexed per element.
fn start_is_index_independent(comp: &ast::Component) -> bool {
    comp.start_has_each || matches!(comp.start, ast::Expression::Empty { .. })
}

fn modifications_are_index_independent(input: &HomogeneityInput<'_>) -> HomogeneityVerdict {
    // An array-valued modifier is rewritten per element. A proven scalar was
    // refused before this point, and an unproven value is given to every
    // element unchanged.
    let per_element = input
        .modifier_shapes
        .iter()
        .any(|(_, shape)| *shape == ModifierShape::Array);
    if per_element {
        HomogeneityVerdict::Scalar("per-element modifier")
    } else {
        HomogeneityVerdict::Compact
    }
}
