//! The constructors an operator record declares (MLS 3.7 §14.3).

use rumoca_core::{Causality, ClassType, DefId};

use crate::{ClassDef, Component, Expression};

/// The operator an operator record declares its constructors under.
pub const CONSTRUCTOR_OPERATOR: &str = "'constructor'";

/// The operator record that declares the `'constructor'` operator `record` is
/// constructed by: `record` itself, or the operator record its short class
/// definition names (MLS 3.7 §4.6, §14.1).
fn constructor_owner<'a>(
    record: &'a ClassDef,
    class: &impl Fn(DefId) -> Option<&'a ClassDef>,
) -> Option<&'a ClassDef> {
    let mut visited = Vec::new();
    let mut pending = vec![record];
    while let Some(candidate) = pending.pop() {
        if !candidate.operator_record || visited.contains(&candidate.def_id) {
            continue;
        }
        visited.push(candidate.def_id);
        if candidate.classes.contains_key(CONSTRUCTOR_OPERATOR) {
            return Some(candidate);
        }
        pending.extend(
            candidate
                .extends
                .iter()
                .filter_map(|extend| extend.base_def_id)
                .filter_map(class),
        );
    }
    None
}

/// The constructor functions of `record` when its calls are calls of them
/// (MLS 3.7 §14.3): an operator record that declares `'constructor'` has no
/// automatic record constructor. `None` for every other record, and for one
/// whose only constructor function is the field identity
/// ([`is_field_identity_constructor`]), which constructs what the automatic
/// constructor does.
pub fn declared_record_constructors<'a>(
    record: &'a ClassDef,
    class: impl Fn(DefId) -> Option<&'a ClassDef>,
) -> Option<Vec<&'a ClassDef>> {
    let owner = constructor_owner(record, &class)?;
    let operator = owner.classes.get(CONSTRUCTOR_OPERATOR)?;
    let functions: Vec<&ClassDef> = if operator.class_type == ClassType::Function {
        vec![operator]
    } else {
        operator
            .classes
            .values()
            .filter(|function| function.class_type == ClassType::Function)
            .collect()
    };
    let identity = matches!(functions.as_slice(), [function]
        if is_field_identity_constructor(owner, function, owner.components.keys()));
    (!identity).then_some(functions)
}

/// Whether `function`, a constructor function of operator record `record`
/// with fields `fields`, gives each field the input of the same name and
/// nothing else (`Complex.'constructor'.fromReal`).
pub fn is_field_identity_constructor<'f>(
    record: &ClassDef,
    function: &ClassDef,
    fields: impl ExactSizeIterator<Item = &'f String>,
) -> bool {
    let inputs = function
        .components
        .values()
        .filter(|component| matches!(component.causality, Causality::Input(_)))
        .collect::<Vec<_>>();
    let outputs = function
        .components
        .values()
        .filter(|component| matches!(component.causality, Causality::Output(_)))
        .collect::<Vec<_>>();
    inputs.len() == fields.len()
        && inputs
            .iter()
            .zip(fields)
            .all(|(input, field)| input.name == *field)
        && matches!(outputs.as_slice(), [output] if is_identity_output(record, output, &inputs))
}

fn is_identity_output(record: &ClassDef, output: &Component, inputs: &[&Component]) -> bool {
    if output.type_def_id.or(output.type_name.def_id) != record.def_id
        || output.modifications.len() != inputs.len()
    {
        return false;
    }
    inputs.iter().all(|input| {
        output
            .modifications
            .get(&input.name)
            .is_some_and(|value| is_input_reference(value, input))
    })
}

fn is_input_reference(value: &Expression, input: &Component) -> bool {
    let Expression::ComponentReference(reference) = value else {
        return false;
    };
    let [part] = reference.parts.as_slice() else {
        return false;
    };
    part.ident.text.as_ref() == input.name
        && part.subs.as_ref().is_none_or(Vec::is_empty)
        && reference.root_def_id() == input.def_id
}
