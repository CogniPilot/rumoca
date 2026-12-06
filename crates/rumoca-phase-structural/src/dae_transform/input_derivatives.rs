//! Derivatives of inputs as further inputs (SPEC_0040 STRUCT-T11), as
//! OpenModelica's `--fmiInputDerivatives` exports them.
//!
//! Index reduction differentiates a constraint. Where the constraint reads an
//! input `u` (a level fixed by a boundary input, say), its derivative needs
//! `der(u)`, which the model cannot compute. The reduction then reads an input
//! named `der(u)` that the environment supplies: an importer that knows `u`
//! over time knows its derivative too.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_core::VarName;
use rumoca_ir_dae as dae;

use crate::StructuralError;

/// The name of the derivative input of `name`.
pub(super) fn derivative_name(name: &VarName) -> VarName {
    VarName::new(format!("der({name})"))
}

/// Per variable ordinal: for an input with a derivative input, the ordinal of
/// that derivative input.
pub(super) fn derivative_inputs(view: dae::DaeView<'_>) -> Vec<Option<u32>> {
    let inputs = view
        .variables()
        .filter(|(_, variable)| variable.role() == dae::VariableRole::Input)
        .map(|(id, variable)| (variable.name().clone(), id.index()))
        .collect::<BTreeMap<_, _>>();
    view.variables()
        .map(|(_, variable)| {
            (variable.role() == dae::VariableRole::Input)
                .then(|| inputs.get(&derivative_name(variable.name())).copied())
                .flatten()
        })
        .collect()
}

/// Declare a derivative input for every continuous Real input that a
/// continuous equation reads, that has none yet and whose derivative input is
/// not named in `except` (one a previous reduction left unread).
///
/// Returns `None` when there is no such input, leaving the source untouched.
pub fn add_input_derivatives(
    model: &dae::Dae,
    except: &[VarName],
) -> Result<Option<dae::Dae>, StructuralError> {
    let inputs = model.inspect(|view| {
        let mut inputs = candidates(view);
        inputs.retain(|&input| {
            let variable = view
                .variable(view.variable_id(input as usize).expect("input exists"))
                .expect("input declaration resolves");
            !except.contains(&derivative_name(variable.name()))
        });
        inputs
    });
    if inputs.is_empty() {
        return Ok(None);
    }
    super::reconstruction::rebuild_input_derivatives(model, &inputs).map(Some)
}

/// The generated derivative inputs of `model` that no equation reads, by name.
pub fn unread_input_derivatives(model: &dae::Dae) -> Vec<VarName> {
    model.inspect(|view| {
        let read = inputs_read(view, true);
        view.variables()
            .filter(|(id, variable)| {
                variable.role() == dae::VariableRole::Input
                    && variable.origin() == dae::VariableOrigin::Generated
                    && !read.contains(&id.index())
            })
            .map(|(_, variable)| variable.name().clone())
            .collect()
    })
}

fn candidates(view: dae::DaeView<'_>) -> Vec<u32> {
    let derivatives = derivative_inputs(view);
    let read = inputs_read(view, false);
    view.variables()
        .filter(|(id, variable)| {
            variable.role() == dae::VariableRole::Input
                && variable.variability() == dae::ExpressionVariability::Continuous
                && variable.value_type().scalar_type() == dae::ScalarType::Real
                && derivatives[id.index() as usize].is_none()
                && read.contains(&id.index())
        })
        .map(|(id, _)| id.index())
        .collect()
}

/// The inputs the continuous equations read, and with `initialization` the
/// initial equations too.
fn inputs_read(view: dae::DaeView<'_>, initialization: bool) -> BTreeSet<u32> {
    let mut roots = Vec::new();
    for owner in view.continuous_owners() {
        match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => roots.push(equation.residual()),
            dae::ContinuousOwnerView::Structured { family, .. } => {
                roots.extend(family.bodies().iter());
            }
        }
    }
    for owner in view.initialization_owners().filter(|_| initialization) {
        match owner {
            dae::InitializationOwnerView::Residual { equation, .. } => {
                roots.push(equation.residual());
            }
            dae::InitializationOwnerView::Structured { family, .. } => {
                roots.extend(family.bodies().iter());
            }
        }
    }
    let mut read = BTreeSet::new();
    dae::ExpressionTraversal::new().visit_pruned(view, roots, |_, node| {
        if let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Input(input)) =
            node.operation()
        {
            read.insert(input.index());
        }
        true
    });
    read
}
