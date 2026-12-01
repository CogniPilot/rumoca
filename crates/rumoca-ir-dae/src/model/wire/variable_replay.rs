//! Replay of the wire variable records into the IR: each record becomes the
//! attributes of one checked `variables.define` on its reserved slot.

use super::*;

pub(super) fn define_variables<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    reservations: Vec<VariableReservation<'dae>>,
) -> Result<(), DaeConstructionError> {
    for (index, (variable, reservation)) in wire.variables.iter().zip(reservations).enumerate() {
        let Some(attributes) = &variable.attributes else {
            return Err(incomplete("variable", index, variable.declaration));
        };
        let mapped_expression =
            |raw| mapped(&ids.expressions, raw, "expression", variable.declaration);
        let attributes = VariableAttributes {
            component_ref: attributes.component_ref.clone(),
            binding: attributes.binding.map(mapped_expression).transpose()?,
            start: attributes.start.map(mapped_expression).transpose()?,
            fixed: attributes.fixed.clone(),
            min: attributes.min.map(mapped_expression).transpose()?,
            max: attributes.max.map(mapped_expression).transpose()?,
            nominal: attributes.nominal.map(mapped_expression).transpose()?,
            unit: attributes.unit.clone(),
            display_unit: attributes.display_unit.clone(),
            state_select: attributes.state_select,
            description: attributes.description.clone(),
            enumeration: attributes.enumeration.clone(),
            physical: attributes.physical.clone(),
            causality: attributes.causality,
            declared_causality: attributes.declared_causality,
            is_tunable: attributes.is_tunable,
            is_held: attributes.is_held,
            evaluable: attributes.evaluable,
            origin: attributes.origin,
        };
        dae.variables(|variables| variables.define(reservation, attributes, variable.declaration))?;
    }
    Ok(())
}
