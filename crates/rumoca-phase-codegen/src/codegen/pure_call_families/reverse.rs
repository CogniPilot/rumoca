//! On-demand device or host entry for a checked Solve pullback.
//! A primal-only render never materializes a derivative print plan.

mod choice;

use self::choice::Choice;
use super::{OwnerView, PureCallFamilies, owner_entry_json, prepare_typed_body, rename_calls};
use crate::{differentiation::Policy, errors::CodegenError};
use minijinja::{Error, ErrorKind, Value};
use rumoca_ir_solve as solve;
use rumoca_phase_schedule::differentiation::Direction;
use serde_json::Value as Json;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

impl PureCallFamilies {
    /// Existing consumers request the exact reverse program.
    pub(in crate::codegen) fn reverse_lookup(&self, model: Arc<solve::SolveModel>) -> Value {
        self.product_lookup(model, None)
    }

    /// A VJP admits a column sweep only when the target permits it.
    pub(in crate::codegen) fn pullback_lookup(
        &self,
        model: Arc<solve::SolveModel>,
        policy: Option<&Policy>,
    ) -> Result<Value, CodegenError> {
        let choice = policy
            .map(|policy| Choice::new(policy, &self.symbols))
            .transpose()?;
        Ok(self.product_lookup(model, choice))
    }

    fn product_lookup(&self, model: Arc<solve::SolveModel>, choice: Option<Choice>) -> Value {
        let symbols = self.symbols.clone();
        let budget = self.local_budget;
        Value::from_function(move |id: u32, private: Option<Vec<usize>>| {
            product_entry(
                &model.pure_calls,
                &symbols,
                budget,
                id,
                choice.as_ref(),
                private,
            )
            .map_err(|err| Error::new(ErrorKind::InvalidOperation, err.to_string()))
        })
    }
}

fn product_entry(
    table: &solve::SolvePureCallTable,
    symbols: &[u32],
    budget: u64,
    id: u32,
    choice: Option<&Choice>,
    private: Option<Vec<usize>>,
) -> Result<Value, CodegenError> {
    let owner = table
        .owners()
        .get(id as usize)
        .filter(|owner| owner.id().index() == id && symbols.get(id as usize) == Some(&id))
        .ok_or_else(|| CodegenError::template(format!("no retained typed entry {id}")))?;
    if let Some(choice) = choice {
        let plan = choice.select(table, owner, true)?;
        if plan.direction == Direction::Forward {
            if let Some(forward) = table
                .forward_pullback(owner.id())
                .map_err(|e| CodegenError::template(e.to_string()))?
            {
                let mut entry = entry_json(owner, &forward, budget, private)?;
                entry["ad_mode"] = "forward".into();
                entry["ad_sweeps"] = plan.sweeps.into();
                entry["directions"] = Json::Array(directions(
                    table,
                    id,
                    budget,
                    &mut entry,
                    choice.paired_tangents(),
                )?);
                return Ok(Value::from_serialize(entry));
            }
            // A directional site alone does not prove a complete pullback
            // ABI. Re-select with the unavailable transformation removed.
            choice.select(table, owner, false)?;
        }
    }
    let Some(reverse) = owner.reverse() else {
        return Ok(Value::from(()));
    };
    let mut entry = entry_json(owner, reverse, budget, private)?;
    rename_calls(&mut entry, &mut |_| {
        Err(CodegenError::template(
            "unlinked callee in a typed reverse owner",
        ))
    })?;
    entry["ad_mode"] = "reverse".into();
    entry["ad_sweeps"] = 1.into();
    Ok(Value::from_serialize(entry))
}

fn entry_json(
    owner: &solve::SolvePureCallOwner,
    product: &solve::SolvePureCallReverseOwner,
    budget: u64,
    private: Option<Vec<usize>>,
) -> Result<Json, CodegenError> {
    prepare_typed_body(product.body(), budget)?;
    let mut entry = serde_json::to_value(OwnerView {
        id: owner.id(),
        inputs: product.inputs(),
        outputs: product.outputs(),
        body: product.body().host_print_view(),
        source_predicate_outputs: BTreeMap::new(),
    })
    .map_err(|err| CodegenError::template(err.to_string()))?;
    entry["typed_only"] = true.into();
    if let Some(private) = private {
        super::device::bind(&mut entry, product.body(), product.outputs(), private)?;
    }
    Ok(entry)
}

/// Link only the directional closure, independent of the primal entry
/// projection. Every reference is to a checked owner of the same table.
fn directions(
    table: &solve::SolvePureCallTable,
    root: u32,
    budget: u64,
    product: &mut Json,
    paired: bool,
) -> Result<Vec<Json>, CodegenError> {
    let mut pending = BTreeSet::new();
    let mut linked = BTreeMap::new();
    rename_calls(product, &mut |callee| {
        if callee != root as usize {
            return Err(CodegenError::template("unexpected call in a column sweep"));
        }
        pending.insert(callee);
        Ok(root)
    })?;
    while let Some(index) = pending.pop_last() {
        if linked.contains_key(&index) {
            continue;
        }
        let owner = table
            .owners()
            .get(index)
            .ok_or_else(|| CodegenError::template("unissued directional callee"))?;
        let tangent = owner
            .directional()
            .ok_or_else(|| CodegenError::template("missing checked directional callee"))?;
        let scheduled;
        let body = if paired {
            scheduled = table
                .paired_directional_body(owner.id())
                .map_err(|error| CodegenError::template(error.to_string()))?
                .ok_or_else(|| CodegenError::template("missing checked paired directional body"))?;
            &scheduled
        } else {
            tangent.body()
        };
        prepare_typed_body(body, budget)?;
        let mut entry = owner_entry_json(owner, true, body)?;
        entry["typed_only"] = true.into();
        rename_calls(&mut entry, &mut |callee| {
            if callee >= index {
                return Err(CodegenError::template("recursive directional callee"));
            }
            pending.insert(callee);
            u32::try_from(callee).map_err(|_| CodegenError::template("oversized callee index"))
        })?;
        linked.insert(index, entry);
    }
    Ok(linked.into_values().collect())
}
