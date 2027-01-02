//! Check the small, explicit IR assurance claim mapping without assigning
//! machine-proof credit to unexecuted harnesses or claiming the entire catalog.
use serde_json::Value;
use std::collections::BTreeSet;
use std::fs;
use std::path::Path;

fn field<'a>(row: &'a Value, key: &str) -> &'a str {
    row[key]
        .as_str()
        .filter(|s| !s.trim().is_empty())
        .unwrap_or_else(|| panic!("missing {key}: {row}"))
}

fn check_reference(root: &Path, reference: &Value, key: &str) {
    let path = field(reference, "file");
    assert!(!Path::new(path).is_absolute() && !path.split('/').any(|part| part == ".."));
    let text =
        fs::read_to_string(root.join(path)).unwrap_or_else(|error| panic!("{path}: {error}"));
    let symbol = field(reference, key);
    use syn::visit::Visit;
    #[derive(Default)]
    struct Declarations {
        functions: BTreeSet<String>,
        tests: BTreeSet<String>,
    }
    impl<'ast> Visit<'ast> for Declarations {
        fn visit_item_fn(&mut self, item: &'ast syn::ItemFn) {
            self.functions.insert(item.sig.ident.to_string());
            if item.attrs.iter().any(|a| a.path().is_ident("test")) {
                self.tests.insert(item.sig.ident.to_string());
            }
            syn::visit::visit_item_fn(self, item);
        }
        fn visit_impl_item_fn(&mut self, item: &'ast syn::ImplItemFn) {
            self.functions.insert(item.sig.ident.to_string());
            syn::visit::visit_impl_item_fn(self, item);
        }
    }
    let parsed = syn::parse_file(&text).expect("parse cited Rust source");
    let mut inventory = Declarations::default();
    inventory.visit_file(&parsed);
    let declarations = if key == "test" {
        inventory.tests
    } else {
        inventory.functions
    };
    assert!(
        declarations.contains(symbol),
        "missing {key} declaration {symbol} in {path}"
    );
}

fn validate(root: &Path, registry: &Value) {
    assert_eq!(registry["schema_version"], 1);
    assert_eq!(registry["default_status"], "unmapped");
    assert_eq!(
        registry["complete"], false,
        "pilot registry cannot claim every IR fact"
    );
    assert_eq!(registry["claim_level"], "source_evidence_mapping_only");
    let catalog = fs::read_to_string(root.join(field(registry, "catalog"))).unwrap();
    let claimed: BTreeSet<_> = registry["claimed_scope"]
        .as_array()
        .unwrap()
        .iter()
        .map(|v| v.as_str().unwrap())
        .collect();
    let mut found = BTreeSet::new();
    for row in registry["facts"].as_array().unwrap() {
        let id = field(row, "id");
        assert!(found.insert(id), "duplicate fact {id}");
        let contract = field(row, "contract");
        assert!(
            catalog.lines().any(|line| {
                line.strip_prefix("| ").is_some_and(|line| {
                    line.starts_with(&format!("{contract} |"))
                        || line.starts_with(&format!("{contract}:"))
                })
            }),
            "unresolved catalog contract {contract}"
        );
        assert!(!field(row, "claim").is_empty() && !field(row, "remaining").is_empty());
        let status = field(row, "status");
        assert!(matches!(status, "mapped" | "unqualified"));
        if claimed.contains(id) {
            assert_eq!(
                status, "mapped",
                "unqualified fact in claimed mapping scope: {id}"
            );
        }
        check_reference(root, &row["owner"], "symbol");
        check_reference(root, &row["positive"], "test");
        check_reference(root, &row["negative"], "test");
        for category in ["bounded_rust_proof", "mathematical_theorem"] {
            let proof = &row[category];
            match field(proof, "status") {
                "pending" | "not_applicable" => {
                    field(proof, "reason");
                    if proof.get("harness").is_some() {
                        let manifest: Value = serde_json::from_slice(
                            &fs::read(root.join(field(proof, "manifest"))).unwrap(),
                        )
                        .unwrap();
                        assert!(
                            manifest["proofs"]
                                .as_array()
                                .unwrap()
                                .iter()
                                .any(|p| p["harness"] == proof["harness"]),
                            "pending harness not registered"
                        );
                        field(proof, "receipt");
                    }
                }
                "mapped" if category == "mathematical_theorem" => {
                    let text = fs::read_to_string(root.join(field(proof, "file"))).unwrap();
                    assert!(text.contains(&format!("theorem {}", field(proof, "symbol"))));
                    field(proof, "scope");
                }
                other => panic!("unsupported proof credit {other} for {id}"),
            }
        }
    }
    assert!(
        claimed.is_subset(&found),
        "claimed mapping scope contains an unmapped fact"
    );
}

#[test]
fn ir_assurance_mapping_has_owned_positive_and_negative_evidence() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap();
    let registry: Value = serde_json::from_slice(
        &fs::read(root.join("infra/verification/ir-assurance.json")).unwrap(),
    )
    .unwrap();
    validate(root, &registry);
}

#[test]
fn ir_assurance_mapping_refuses_unqualified_or_missing_claims() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap();
    let registry: Value = serde_json::from_slice(
        &fs::read(root.join("infra/verification/ir-assurance.json")).unwrap(),
    )
    .unwrap();
    for id in ["matrix-wire-derived-pattern", "nonexistent-fact"] {
        let mut mutant = registry.clone();
        mutant["claimed_scope"] = serde_json::json!([id]);
        assert!(std::panic::catch_unwind(|| validate(root, &mutant)).is_err());
    }
}
