//! Flat-owned storage for external library state and host inputs.

use crate::FlattenError;
use rumoca_core::{Expression, Span, VarName};
use rumoca_ir_flat as flat;

/// Allocate on the same occurrence graph as every other materialized
/// variable, including aggregates that have no entry in `flat.variables`.
pub(crate) fn protected_integer(
    flat: &mut flat::Model,
    name: VarName,
    start: Expression,
    span: Span,
) -> Result<flat::Variable, FlattenError> {
    let type_id = scalar_integer_type(flat)?;
    let instance_id = flat.materialize_instance(flat::InstanceRelation {
        owner: None,
        declaration: None,
        indices: Box::default(),
        kind: flat::InstanceKind::Materialized,
    });
    flat.variable_type_names
        .insert(name.clone(), "Integer".to_owned());
    Ok(flat::Variable {
        instance_id,
        name,
        type_id,
        start: Some(start),
        fixed: Some(vec![true]),
        is_discrete_type: true,
        is_primitive: true,
        is_protected: true,
        ..flat::Variable::empty_with_span(span)
    })
}

/// The effective type of a scalar Integer instance, issued when the model has
/// none; the shape is interned when Flat effective types are finalized.
fn scalar_integer_type(flat: &mut flat::Model) -> Result<rumoca_core::TypeId, FlattenError> {
    let integer = flat.predefined_types.integer;
    let scalar = rumoca_core::EffectiveType::new(integer, integer, [])
        .map_err(|error| FlattenError::internal(format!("Integer effective type: {error:?}")))?;
    if let Some((id, _)) = flat
        .effective_types
        .iter()
        .find(|(_, effective)| **effective == scalar)
    {
        return Ok(*id);
    }
    let id = rumoca_core::TypeId::new(
        flat.effective_types
            .keys()
            .map(|id| id.index())
            .chain([integer.index()])
            .max()
            .map_or(0, |max| max + 1),
    );
    flat.effective_types.insert(id, scalar);
    Ok(id)
}
