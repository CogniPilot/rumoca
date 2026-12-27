//! On-demand device or host entry for an existing Solve pullback.
//! The forward-only render never materializes a reverse print plan.

use super::{OwnerView, PureCallFamilies, prepare_typed_body, rename_calls};
use crate::errors::CodegenError;
use minijinja::{Error, ErrorKind, Value};
use rumoca_ir_solve as solve;
use std::collections::BTreeMap;
use std::sync::Arc;

impl PureCallFamilies {
    /// Resolve a complete retained entry. A demand-specific entry may have
    /// omitted results and cannot use the complete cotangent interface.
    pub(in crate::codegen) fn reverse_lookup(&self, model: Arc<solve::SolveModel>) -> Value {
        let symbols = self.symbols.clone();
        let budget = self.local_budget;
        Value::from_function(move |id: u32| {
            reverse_entry(&model.pure_calls, &symbols, budget, id)
                .map_err(|err| Error::new(ErrorKind::InvalidOperation, err.to_string()))
        })
    }
}

fn reverse_entry(
    table: &solve::SolvePureCallTable,
    symbols: &[u32],
    budget: u64,
    id: u32,
) -> Result<Value, CodegenError> {
    let owner = table
        .owners()
        .get(id as usize)
        .filter(|owner| owner.id().index() == id && symbols.get(id as usize) == Some(&id))
        .ok_or_else(|| CodegenError::template(format!("no retained typed entry {id}")))?;
    let Some(reverse) = owner.reverse() else {
        return Ok(Value::from(()));
    };
    prepare_typed_body(reverse.body(), budget)?;
    let mut entry = serde_json::to_value(OwnerView {
        id: owner.id(),
        inputs: reverse.inputs(),
        outputs: reverse.outputs(),
        body: reverse.body().host_print_view(),
        source_predicate_outputs: BTreeMap::new(),
    })
    .map_err(|err| CodegenError::template(err.to_string()))?;
    // Nested reverse sweeps are inlined by Solve. A remaining call would
    // need its own derivative ABI and cannot address a primal symbol.
    rename_calls(&mut entry, &mut |_| {
        Err(CodegenError::template(
            "unlinked callee in a typed reverse owner",
        ))
    })?;
    entry["typed_only"] = true.into();
    Ok(Value::from_serialize(entry))
}
