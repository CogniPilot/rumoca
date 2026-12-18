//! Borrow the exact family key from an already routed owner.

use serde::{Serialize, Serializer, ser::SerializeMap};
use serde_json::{Map, Value as Json};

struct Canonical<'a> {
    value: &'a Json,
    omit: &'static str,
}

impl<'a> Canonical<'a> {
    fn child(value: &'a Json) -> Self {
        Self {
            value,
            omit: "provenance",
        }
    }

    fn root(value: &'a Json) -> Self {
        Self { value, omit: "id" }
    }

    fn object<S: Serializer>(
        self,
        fields: &'a Map<String, Json>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        let mut entries = fields.iter();
        let omitted = fields.keys().any(|key| key == self.omit);
        let mut map = serializer.serialize_map(Some(fields.len() - usize::from(omitted)))?;
        // Match the catalog's existing swap-removal order without copying
        // the object. The root has an id; nested records have provenance.
        let last = if omitted { entries.next_back() } else { None };
        for (key, value) in entries {
            let (key, value) = if key == self.omit {
                last.unwrap()
            } else {
                (key, value)
            };
            map.serialize_entry(key, &Self::child(value))?;
        }
        map.end()
    }
}

impl Serialize for Canonical<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match self.value {
            Json::Object(fields) => Self {
                value: self.value,
                omit: self.omit,
            }
            .object(fields, serializer),
            Json::Array(items) => serializer.collect_seq(items.iter().map(Self::child)),
            scalar => scalar.serialize(serializer),
        }
    }
}

pub(super) fn key(primal: &Json, directional: Option<&Json>) -> Result<String, serde_json::Error> {
    serde_json::to_string(&(Canonical::root(primal), directional.map(Canonical::root)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn borrowed_key_preserves_existing_order_and_literal_bits() {
        let value = serde_json::json!({
            "id": 17,
            "body": {
                "kind": "fold",
                "provenance": 12,
                "children": [{"provenance": 15, "literal": -0.0}, {"last": true, "provenance": 16}],
                "last": 9,
            },
            "outputs": []
        });
        let mut expected = value.clone();
        expected.as_object_mut().unwrap().remove("id");
        let body = expected["body"].as_object_mut().unwrap();
        body.remove("provenance");
        for child in body["children"].as_array_mut().unwrap() {
            child.as_object_mut().unwrap().remove("provenance");
        }
        assert_eq!(
            key(&value, Some(&value)).unwrap(),
            serde_json::to_string(&(&expected, Some(&expected))).unwrap()
        );
    }
}
