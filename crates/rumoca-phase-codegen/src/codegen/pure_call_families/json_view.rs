//! Borrow nested values from the immutable routed family catalog.

use std::{fmt, sync::Arc};

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use self_cell::self_cell;
use serde_json::Value as Json;

#[derive(Debug)]
struct JsonArray(Arc<Vec<Json>>);

pub(super) fn array_value(entries: Arc<Vec<Json>>) -> Value {
    Value::from_object(JsonArray(entries))
}

pub(super) fn array_entries(array: &Value) -> Option<&[Json]> {
    Some(array.downcast_object_ref::<JsonArray>()?.0.as_slice())
}

impl Object for JsonArray {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.0.len())
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let index = key.as_usize()?;
        let json = self.0.get(index)?;
        Some(node_value(json, || {
            Cursor::new(Owner::Array(Arc::clone(&self.0)), |owner| match owner {
                Owner::Array(entries) => &entries[index],
                Owner::Parent(_) => unreachable!("a root node borrows its catalog"),
            })
        }))
    }
}

enum Owner {
    Array(Arc<Vec<Json>>),
    Parent(Arc<JsonNode>),
}

type JsonRef<'a> = &'a Json;

self_cell! {
    struct Cursor {
        owner: Owner,

        #[covariant]
        dependent: JsonRef,
    }
}

struct JsonNode {
    cursor: Cursor,
    repr: ObjectRepr,
}

impl fmt::Debug for JsonNode {
    fn fmt(&self, output: &mut fmt::Formatter<'_>) -> fmt::Result {
        output.debug_tuple("JsonNode").field(&self.repr).finish()
    }
}

fn node_value(json: &Json, cursor: impl FnOnce() -> Cursor) -> Value {
    let repr = match json {
        Json::Array(_) => ObjectRepr::Seq,
        Json::Object(_) => ObjectRepr::Map,
        _ => return Value::from_serialize(json),
    };
    Value::from_object(JsonNode {
        cursor: cursor(),
        repr,
    })
}

impl JsonNode {
    fn json(&self) -> &Json {
        self.cursor.borrow_dependent()
    }

    fn child(
        self: &Arc<Self>,
        get: impl for<'a> Fn(&'a Json) -> Option<&'a Json>,
    ) -> Option<Value> {
        let json = get(self.json())?;
        Some(node_value(json, || {
            Cursor::new(Owner::Parent(Arc::clone(self)), |owner| match owner {
                Owner::Parent(parent) => {
                    get(parent.json()).expect("the selected child is immutable")
                }
                Owner::Array(_) => unreachable!("a nested node borrows its parent"),
            })
        }))
    }
}

impl Object for JsonNode {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        self.repr
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        match self.json() {
            Json::Array(items) => Enumerator::Seq(items.len()),
            Json::Object(fields) => Enumerator::Iter(Box::new(
                fields
                    .keys()
                    .cloned()
                    .map(Value::from)
                    .collect::<Vec<_>>()
                    .into_iter(),
            )),
            _ => Enumerator::Empty,
        }
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        match self.repr {
            ObjectRepr::Map => self.get_value_by_str(key.as_str()?),
            ObjectRepr::Seq => {
                let index = key.as_usize()?;
                self.child(|json| json.get(index))
            }
            _ => None,
        }
    }

    fn get_value_by_str(self: &Arc<Self>, key: &str) -> Option<Value> {
        self.child(|json| json.get(key))
    }
}

#[cfg(test)]
mod tests;
