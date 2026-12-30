// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Traverse the final symbol routing, including demand-specific definitions.
//! A target that calls a subset of the checked primal entries needs only their
//! transitive definitions. Keep catalog order and borrow the original views.

use std::collections::{BTreeMap, BTreeSet};

use minijinja::{Error, ErrorKind, Value};
use serde_json::Value as Json;

use super::json_view;

pub(super) fn definition_symbol(view: &Json) -> Option<String> {
    match (&view["symbol"], &view["id"]) {
        (Json::String(symbol), _) => Some(symbol.clone()),
        (_, Json::Number(id)) => Some(id.to_string()),
        _ => None,
    }
}

pub(super) fn visit_calls(view: &Json, visit: &mut impl FnMut(Option<String>, bool)) {
    match view {
        Json::Object(fields) => {
            if fields.get("operation").and_then(Json::as_str) == Some("call") {
                let callee = match (fields.get("callee_symbol"), fields.get("owner")) {
                    (Some(Json::String(symbol)), _) => Some(symbol.clone()),
                    (_, Some(Json::Number(owner))) => Some(owner.to_string()),
                    _ => None,
                };
                let private = fields.get("private_call").and_then(Json::as_bool) == Some(true);
                visit(callee, private);
            }
            fields.values().for_each(|field| visit_calls(field, visit));
        }
        Json::Array(items) => items.iter().for_each(|item| visit_calls(item, visit)),
        _ => {}
    }
}

fn invalid(detail: impl Into<String>) -> Error {
    Error::new(ErrorKind::InvalidOperation, detail.into())
}

pub(super) fn closure(entries: &[Json], roots: Vec<u32>) -> Result<BTreeSet<usize>, Error> {
    let mut index = BTreeMap::new();
    for (i, entry) in entries.iter().enumerate() {
        let symbol = definition_symbol(entry).ok_or_else(|| invalid("Missing primal symbol"))?;
        if index.insert(symbol, i).is_some() {
            return Err(invalid("Ambiguous primal symbol"));
        }
    }
    let mut needed = BTreeSet::new();
    let mut pending: Vec<_> = roots.into_iter().map(|id| Some(id.to_string())).collect();
    while let Some(next) = pending.pop() {
        let symbol = next.ok_or_else(|| invalid("Missing primal callee"))?;
        let &i = index
            .get(&symbol)
            .ok_or_else(|| invalid(format!("Unknown primal symbol {symbol}")))?;
        if needed.insert(i) {
            visit_calls(&entries[i], &mut |callee, _| pending.push(callee));
        }
    }
    Ok(needed)
}

pub(in crate::codegen) fn primal_closure(owners: Value, roots: Vec<u32>) -> Result<Value, Error> {
    let entries = json_view::array_entries(&owners)
        .ok_or_else(|| invalid("Expected the routed primal owner catalog"))?;
    let needed = closure(entries, roots)?;
    Ok(Value::from_iter(owners.try_iter()?.enumerate().filter_map(
        |(i, value)| needed.contains(&i).then_some(value),
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::sync::Arc;

    #[test]
    fn follows_routed_symbols_in_nested_bodies_once_in_catalog_order() {
        let entries = json_view::array_value(Arc::new(vec![
            json!({"id":12, "body":{"operation":"call","owner":4,"callee_symbol":"4_reads_1"}}),
            json!({"id":4}),
            json!({"id":8}),
            json!({"id":4,"symbol":"4_reads_1","body":[{"then":[{"operation":"call","owner":8}]}]}),
        ]));
        let selected = primal_closure(entries.clone(), vec![8, 12, 12]).unwrap();
        assert_eq!(entries.len(), Some(4));
        assert_eq!(selected.len(), Some(3));
        assert_eq!(
            selected
                .get_item_by_index(0)
                .unwrap()
                .get_attr("id")
                .unwrap(),
            Value::from(12)
        );
        assert_eq!(
            selected
                .get_item_by_index(1)
                .unwrap()
                .get_attr("id")
                .unwrap(),
            Value::from(8)
        );
        assert_eq!(
            selected
                .get_item_by_index(2)
                .unwrap()
                .get_attr("symbol")
                .unwrap(),
            Value::from("4_reads_1")
        );
    }

    #[test]
    fn refuses_bad_roots_or_dangling_edges() {
        let entries = [json!({"id":0,"op":{"operation":"call","owner":1}})];
        assert!(closure(&entries, vec![0]).is_err());
        assert!(closure(&entries, vec![1]).is_err());
        assert!(closure(&entries, vec![]).unwrap().is_empty());
        assert!(closure(&[json!({"id":2}), json!({"id":2})], vec![2]).is_err());
    }
}
