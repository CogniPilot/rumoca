//! The checked component's shared read-only parameters for CUDA rendering.

use std::collections::BTreeMap;

use minijinja::Value;
use rumoca_ir_solve::fmi::FmiCCodegenView;

pub(super) fn view(component: &FmiCCodegenView) -> (Value, Value) {
    let mut locations = BTreeMap::new();
    let mut literals = Vec::new();
    for (base, values) in component.immutable_real_parameter_runs() {
        locations.insert(base, (values.len(), literals.len()));
        literals.extend(values.iter().map(|value| format!("{value:?}")));
    }
    let index = Value::from_function(move |start: usize, count: usize| {
        let (&base, &(length, offset)) = locations.range(..=start).next_back()?;
        let first = start - base;
        (count > 0 && first.checked_add(count)? <= length).then(|| offset + first)
    });
    (Value::from_serialize(literals), index)
}
