//! Read each non-facade source once for the public export and deterministic
//! collection gates. Imports are resolved together only within a crate's src/.

use super::architecture_hardening_support::{
    collect_rs_files, is_non_facade_crate_file, normalized_rel_path, workspace_root,
};
use super::syntax_policy::{Inventory, may_have_public_export};
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::Path;
use std::sync::OnceLock;

#[derive(Default)]
pub(super) struct Findings {
    pub(super) exports: BTreeSet<String>,
    pub(super) unordered: Vec<String>,
}

pub(super) fn workspace() -> &'static Findings {
    static RESULT: OnceLock<Findings> = OnceLock::new();
    RESULT.get_or_init(scan)
}

fn scan() -> Findings {
    let root = workspace_root();
    let mut files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut files);
    files.sort();
    let mut groups = BTreeMap::<String, Vec<String>>::new();
    for path in files {
        let rel = path.strip_prefix(&root).expect("workspace file");
        if is_non_facade_crate_file(rel) {
            let rel = normalized_rel_path(rel);
            let base = rel.split_once("/src/").map_or(&*rel, |(base, _)| base);
            groups.entry(base.into()).or_default().push(rel);
        }
    }
    let mut findings = Findings::default();
    for (base, paths) in groups {
        let inventory = inventory_for(&root, &base, paths);
        findings.record(&base, &inventory);
    }
    findings
}

fn inventory_for(root: &Path, base: &str, paths: Vec<String>) -> Inventory {
    let mut inventory = Inventory::default();
    for path in paths {
        let source =
            fs::read_to_string(root.join(&path)).unwrap_or_else(|err| panic!("read {path}: {err}"));
        if path == base && !may_have_public_export(&source) {
            continue;
        }
        let file = path.split_once("/src/").map_or("lib.rs", |(_, file)| file);
        inventory
            .add(file, &source)
            .unwrap_or_else(|error| panic!("parse {path}: {error}"));
    }
    inventory
}

impl Findings {
    fn record(&mut self, base: &str, inventory: &Inventory) {
        if base.ends_with(".rs") {
            for item in inventory.foreign() {
                let suffix = item.strip_prefix("lib.rs").expect("standalone file");
                self.exports.insert(format!("{base}{suffix}"));
            }
            return;
        }
        self.exports.extend(
            inventory
                .foreign()
                .into_iter()
                .map(|item| format!("{base}/src/{item}")),
        );
        if base.starts_with("crates/rumoca-ir-") {
            self.unordered.extend(
                inventory
                    .unordered()
                    .into_iter()
                    .map(|item| format!("{base}/src/{item}")),
            );
        }
    }
}
