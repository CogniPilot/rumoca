//! The Real extremum helper names are written in one table.
//!
//! A generated unit defines exactly the helpers it calls because a printer can
//! only get a helper's name from `rumoca-phase-codegen`'s `real_extremum`,
//! which records the call. A name written anywhere else would be a call
//! without a definition, or an unused definition that `-Werror` rejects.

use super::architecture_hardening_support::workspace_root;
use std::path::Path;

/// The one file that writes the names.
const TABLE: &str = "codegen/real_extremum.rs";

/// The helper names, whole or assembled from an operator.
const NAME: &str = "rumoca_real_m";
const ASSEMBLED: [&str; 2] = ["rumoca_real_{", "\"rumoca_real_\""];

fn names_a_helper(line: &str) -> bool {
    line.contains(NAME) || ASSEMBLED.iter().any(|prefix| line.contains(prefix))
}

fn is_test(path: &str) -> bool {
    path.contains("/tests/") || path.ends_with("tests.rs")
}

fn collect(directory: &Path, root: &Path, offenders: &mut Vec<String>) {
    for entry in std::fs::read_dir(directory).expect("codegen sources") {
        let path = entry.expect("codegen source entry").path();
        if path.is_dir() {
            collect(&path, root, offenders);
            continue;
        }
        let relative = path
            .strip_prefix(root)
            .expect("path under the codegen sources")
            .to_string_lossy()
            .replace('\\', "/");
        if relative == TABLE || is_test(&relative) {
            continue;
        }
        let Ok(text) = std::fs::read_to_string(&path) else {
            continue;
        };
        offenders.extend(
            text.lines()
                .enumerate()
                .filter(|(_, line)| names_a_helper(line))
                .map(|(index, line)| format!("{relative}:{}: {}", index + 1, line.trim())),
        );
    }
}

#[test]
fn only_the_table_names_a_real_extremum_helper() {
    let root = workspace_root().join("crates/rumoca-phase-codegen/src");
    let table = std::fs::read_to_string(root.join(TABLE)).expect("the helper name table");
    assert!(table.lines().any(names_a_helper), "{TABLE} is the table");
    let mut offenders = Vec::new();
    collect(&root, &root, &mut offenders);
    assert!(
        offenders.is_empty(),
        "get the helper's name from `real_extremum_name`, which records the call: {offenders:#?}"
    );
}

#[test]
fn a_literal_or_assembled_name_is_detected() {
    for line in [
        "rumoca_real_min({{ a }}, {{ b }})",
        "func.call @rumoca_real_{{ op | lower }}(",
        "format!(\"rumoca_real_{name}(\")",
        "{{ \"rumoca_real_\" ~ op }}(",
    ] {
        assert!(names_a_helper(line), "{line}");
    }
    assert!(!names_a_helper(
        "{{ real_extremum_name(\"min\") }}({{ a }}, {{ b }})"
    ));
    assert!(!names_a_helper("rumoca_real_pow({{ a }}, {{ b }})"));
}
