// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! An opt-in typed CUDA interface. The target identifies the results backed
//! by dead, disjoint caller storage. All other calls to that same owner keep
//! the staged interface, including calls in nested Solve regions.

use std::collections::BTreeMap;
use std::sync::Arc;

use minijinja::value::ViaDeserialize;
use minijinja::{Error, ErrorKind, Value};
use rumoca_ir_solve as solve;
use rumoca_phase_solve::staged_outputs::BoundUpdates;
use serde_json::Value as Json;

use super::{PureCallFamilies, json_view, routed};
use crate::errors::CodegenError;

type Bindings = Vec<(u32, Vec<usize>)>;

impl PureCallFamilies {
    pub(in crate::codegen) fn device_closure(&self, model: Arc<solve::SolveModel>) -> Value {
        let owners = self.owners.clone();
        Value::from_function(move |roots: Vec<u32>, bindings: ViaDeserialize<Bindings>| {
            device_closure(&model.pure_calls, &owners, roots, bindings.0)
        })
    }
}

fn invalid(reason: impl Into<String>) -> Error {
    Error::new(ErrorKind::InvalidOperation, reason.into())
}

fn device_closure(
    table: &solve::SolvePureCallTable,
    owners: &Arc<Vec<Json>>,
    roots: Vec<u32>,
    bindings: Bindings,
) -> Result<Value, Error> {
    let mut pending = BTreeMap::new();
    for (id, outputs) in bindings {
        if !roots.contains(&id) || pending.insert(id, outputs).is_some() {
            return Err(invalid("device binding must name a unique retained root"));
        }
    }
    let entries = json_view::array_value(owners.clone());
    let mut selected = Vec::new();
    for index in routed::closure(owners, roots)? {
        let entry = &owners[index];
        let id = entry["id"].as_u64().and_then(|id| u32::try_from(id).ok());
        let binding = id.and_then(|id| pending.remove(&id).map(|outputs| (id, outputs)));
        let Some((id, outputs)) = binding else {
            selected.push(entries.get_item_by_index(index)?);
            continue;
        };
        let owner = table
            .owners()
            .get(id as usize)
            .filter(|owner| owner.id().index() == id)
            .ok_or_else(|| invalid("unissued device owner"))?;
        if entry.get("symbol").is_some()
            || entry.get("packed_leaf").is_some()
            || entry.get("device_gather").is_some()
        {
            return Err(invalid("device bindings require an ordinary typed entry"));
        }
        let mut entry = entry.clone();
        bind(&mut entry, owner.body(), owner.outputs(), outputs)
            .map_err(|error| invalid(error.to_string()))?;
        selected.push(Value::from_serialize(entry));
    }
    if !pending.is_empty() {
        return Err(invalid("device binding outside the projected owner table"));
    }
    Ok(Value::from_iter(selected))
}

pub(super) fn bind(
    entry: &mut Json,
    body: &solve::TypedProgram,
    outputs: &[solve::SolvePureCallOutput],
    private: Vec<usize>,
) -> Result<(), CodegenError> {
    if !private.is_sorted_by(|a, b| a < b)
        || private.iter().any(|&i| {
            outputs.get(i).is_none_or(|output| {
                output.kind() != solve::SolvePureCallOutputKind::Result
                    || output.value_type().scalar_count() <= 1
            })
        })
    {
        return Err(CodegenError::template(
            "device bindings require unique ordered tensor results",
        ));
    }
    let updates = BoundUpdates::for_device_entry(body, &solve::SolveOutputDemand::all());
    if !updates.is_empty() {
        entry["body"]["device_updates"] = serde_json::to_value(updates)
            .map_err(|error| CodegenError::template(error.to_string()))?;
    }
    if !private.is_empty() {
        entry["body"]["device_private"] = private.into();
    }
    Ok(())
}
