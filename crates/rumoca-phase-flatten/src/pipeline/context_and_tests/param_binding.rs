//! The parameter binding view shared by the flatten context's evaluation
//! passes, plus the binding-shape predicates those passes classify with.

use super::*;
use rumoca_eval_flat::constant::DeclaredScalar;

#[derive(Clone, Copy)]
pub(super) struct ParamBinding<'a> {
    pub(super) name: &'a str,
    pub(super) binding: &'a Expression,
    pub(super) may_be_record_alias: bool,
    pub(super) binding_from_modification: bool,
    /// The declared type is String or the declaration is an array, so the
    /// binding value has no scalar inventory.
    pub(super) aggregate: bool,
    /// The declared type is an enumeration (MLS 3.7 §4.8.5), so the binding
    /// value belongs to the enumeration inventory. A parameter of any other
    /// type never holds an enumeration value, whatever its binding spells.
    pub(super) enumeration: bool,
    /// The declared type, which decides the one inventory its value is written
    /// to.
    pub(super) declared: DeclaredType,
}

/// The type of a declaration (MLS 3.7 §4.9), read from its effective type and
/// never from the spelling or the value of its binding.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum DeclaredType {
    /// A predefined scalar type.
    Scalar(DeclaredScalar),
    /// An enumeration, a record or a clock.
    Other,
    /// The model carries no effective type for the declaration.
    Unknown,
}

impl DeclaredType {
    pub(super) fn of(flat: &Model, var: &flat::Variable) -> Self {
        let Some(effective) = flat.effective_types.get(&var.type_id) else {
            return Self::Unknown;
        };
        DeclaredScalar::of(effective, &flat.predefined_types).map_or(Self::Other, Self::Scalar)
    }

    /// Whether a pass that fills the inventory of `wanted` evaluates a
    /// declaration of this type.
    pub(super) fn is(self, wanted: DeclaredScalar) -> bool {
        self == Self::Scalar(wanted) || self == Self::Unknown
    }
}

pub(super) fn is_array_literal_binding(binding: &Expression) -> bool {
    matches!(binding, Expression::Array { .. })
}

/// True when `binding` is a bare component reference rather than an
/// enumeration literal path (MLS 3.7 §4.8.5) or a composed expression.
pub(super) fn is_plain_component_reference(binding: &Expression) -> bool {
    matches!(
        binding,
        Expression::VarRef {
            name, subscripts, ..
        } if subscripts.is_empty() && !looks_like_enum_literal_path(name.as_str())
    )
}

/// True when `var` is declared with the predefined String type.
pub(super) fn is_string_variable(flat: &Model, var: &flat::Variable) -> bool {
    flat.effective_types
        .get(&var.type_id)
        .is_some_and(|effective| effective.canonical_type() == flat.predefined_types.string)
}
