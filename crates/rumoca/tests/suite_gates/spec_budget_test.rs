//! SPEC_0000 §3 / §3a enforcement: spec set size and per-spec word/line
//! budgets. Runs on every CI build so spec sprawl and spec bloat cannot
//! regress without an explicit status change.
//!
//! Caps (SPEC_0000 §3):
//!   - active spec count (ACCEPTED + DRAFT): <= 21
//!   - REFERENCE specs (lookup catalogs like SPEC_0022): uncapped
//!
//! Per-spec budgets (SPEC_0000 §3a):
//!   - ideal: < 1800 words, < 250 lines
//!   - hard cap: <= 2500 words, <= 350 lines

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Path, PathBuf};

const HARD_WORDS: usize = 2500;
const HARD_LINES: usize = 350;
const ACTIVE_SPEC_CAP: usize = 21;

fn workspace_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .expect("workspace root")
        .to_path_buf()
}

fn spec_status(content: &str) -> Option<&str> {
    // Accept both `## Status\nVALUE` and inline `**Status:** VALUE` forms.
    let mut lines = content.lines();
    while let Some(line) = lines.next() {
        let trimmed = line.trim();
        if trimmed.eq_ignore_ascii_case("## Status") {
            return lines.by_ref().map(str::trim).find(|n| !n.is_empty());
        }
        if let Some(rest) = trimmed.strip_prefix("**Status:**") {
            return Some(rest.trim());
        }
    }
    None
}

fn word_count(text: &str) -> usize {
    text.split_whitespace().count()
}

fn line_count(text: &str) -> usize {
    text.lines().count()
}

fn collect_source_files(root: &Path, files: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(root).expect("read source directory") {
        let entry = entry.expect("source directory entry");
        let path = entry.path();
        if path.is_dir() {
            collect_source_files(&path, files);
        } else if path
            .extension()
            .and_then(|extension| extension.to_str())
            .is_some_and(|extension| matches!(extension, "rs" | "md"))
        {
            files.push(path);
        }
    }
}

fn cited_spec_ids(content: &str) -> impl Iterator<Item = &str> {
    content.match_indices("SPEC_").filter_map(|(offset, _)| {
        let id = content.get(offset + 5..offset + 9)?;
        id.bytes().all(|byte| byte.is_ascii_digit()).then_some(id)
    })
}

#[test]
fn test_active_spec_ids_are_unique_and_indexed() {
    let root = workspace_root();
    let spec_dir = root.join("spec");
    let index = fs::read_to_string(spec_dir.join("README.md")).expect("read spec index");
    let mut by_id: BTreeMap<String, Vec<String>> = BTreeMap::new();
    let mut errors = Vec::new();

    for entry in fs::read_dir(&spec_dir).expect("read spec dir") {
        let entry = entry.expect("spec entry");
        let path = entry.path();
        let Some(name) = path.file_name().and_then(|name| name.to_str()) else {
            continue;
        };
        if !path.is_file() || !name.starts_with("SPEC_") || !name.ends_with(".md") {
            continue;
        }
        let Some(id) = name.get(5..9) else {
            errors.push(format!("{name}: malformed spec identifier"));
            continue;
        };
        let content = fs::read_to_string(&path).expect("read spec");
        let heading = format!("# SPEC_{id}:");
        if !content
            .lines()
            .next()
            .is_some_and(|line| line.starts_with(&heading))
        {
            errors.push(format!("{name}: first heading must start with `{heading}`"));
        }
        by_id
            .entry(id.to_string())
            .or_default()
            .push(name.to_string());

        let status = spec_status(&content).unwrap_or("").to_ascii_uppercase();
        if matches!(status.as_str(), "ACCEPTED" | "DRAFT" | "REFERENCE")
            && !index.contains(&format!("({name})"))
        {
            errors.push(format!(
                "{name}: active spec is missing from spec/README.md"
            ));
        }
    }

    for (id, names) in by_id {
        if names.len() > 1 {
            errors.push(format!("SPEC_{id} is used by {}", names.join(", ")));
        }
    }
    assert!(
        errors.is_empty(),
        "spec identity/index violations:\n  {}",
        errors.join("\n  "),
    );
}

#[test]
fn test_source_spec_citations_resolve_to_active_specs() {
    let root = workspace_root();
    let spec_dir = root.join("spec");
    let mut active_ids = BTreeSet::new();
    for entry in fs::read_dir(&spec_dir).expect("read spec dir") {
        let entry = entry.expect("spec entry");
        let path = entry.path();
        let Some(name) = path.file_name().and_then(|name| name.to_str()) else {
            continue;
        };
        if !path.is_file() || !name.starts_with("SPEC_") || !name.ends_with(".md") {
            continue;
        }
        let content = fs::read_to_string(&path).expect("read spec");
        let status = spec_status(&content).unwrap_or("").to_ascii_uppercase();
        if matches!(status.as_str(), "ACCEPTED" | "DRAFT" | "REFERENCE") {
            active_ids.insert(name[5..9].to_string());
        }
    }

    let crates_dir = root.join("crates");
    let mut source_files = Vec::new();
    collect_source_files(&crates_dir, &mut source_files);
    let mut stale = Vec::new();
    for path in source_files {
        let content = fs::read_to_string(&path).expect("read source file");
        for id in cited_spec_ids(&content) {
            if !active_ids.contains(id) {
                let relative = path.strip_prefix(&root).unwrap_or(&path);
                stale.push(format!(
                    "{} cites retired or missing SPEC_{id}",
                    relative.display()
                ));
            }
        }
    }
    stale.sort();
    stale.dedup();

    assert!(
        stale.is_empty(),
        "source citations must resolve to an active spec:\n  {}",
        stale.join("\n  "),
    );
}

#[test]
fn test_specs_respect_size_budgets() {
    let spec_dir = workspace_root().join("spec");
    let mut offenders = Vec::new();

    for entry in fs::read_dir(&spec_dir).expect("read spec dir") {
        let entry = entry.expect("spec entry");
        let path = entry.path();
        if !path.is_file() {
            continue;
        }
        let Some(name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };
        if !name.starts_with("SPEC_") || !name.ends_with(".md") {
            continue;
        }

        let content = fs::read_to_string(&path).expect("read spec");
        let status = spec_status(&content).unwrap_or("UNKNOWN");
        if status.eq_ignore_ascii_case("REFERENCE") {
            // SPEC_0022-style catalogs are exempt per SPEC_0000 §3.
            continue;
        }

        let words = word_count(&content);
        let lines = line_count(&content);

        if words > HARD_WORDS {
            offenders.push(format!(
                "{name}: {words} words exceeds hard cap of {HARD_WORDS} (status={status}). \
SPEC_0000 §3: split, trim, or mark as REFERENCE."
            ));
        }
        if lines > HARD_LINES {
            offenders.push(format!(
                "{name}: {lines} lines exceeds hard cap of {HARD_LINES} (status={status}). \
SPEC_0000 §3: split, trim, or mark as REFERENCE."
            ));
        }
    }

    assert!(
        offenders.is_empty(),
        "specs violate SPEC_0000 §3 size budget:\n  {}",
        offenders.join("\n  "),
    );
}

#[test]
fn test_active_spec_count_under_cap() {
    let spec_dir = workspace_root().join("spec");
    let mut active = Vec::new();

    for entry in fs::read_dir(&spec_dir).expect("read spec dir") {
        let entry = entry.expect("spec entry");
        let path = entry.path();
        if !path.is_file() {
            continue;
        }
        let Some(name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };
        if !name.starts_with("SPEC_") || !name.ends_with(".md") {
            continue;
        }
        let content = fs::read_to_string(&path).expect("read spec");
        let status = spec_status(&content).unwrap_or("").to_ascii_uppercase();
        if status == "ACCEPTED" || status == "DRAFT" {
            active.push(name.to_string());
        }
    }

    assert!(
        active.len() <= ACTIVE_SPEC_CAP,
        "{} active (ACCEPTED+DRAFT) specs exceeds cap of {ACTIVE_SPEC_CAP} (SPEC_0000 §3). \
Either merge specs, move future work to spec/archive/deferred, delete an inactive proposal, or mark one as REFERENCE if it's actually a lookup catalog.\n  Active: {:#?}",
        active.len(),
        active,
    );
}

fn markdown_section<'a>(document: &'a str, heading: &str) -> Option<&'a str> {
    let (_, body) = document.split_once(&format!("\n## {heading}\n"))?;
    Some(
        body.split_once("\n## ")
            .map_or(body, |(section, _)| section),
    )
}

#[test]
fn test_spec_0025_aligns_with_pr_template() {
    // SPEC_0025 mandates the PR template at .github/pull_request_template.md
    // contains a section for every mandatory rule. Mechanical check: every
    // section header named in SPEC_0025's alignment table appears as a header
    // in the PR template, and the size-budget fields match.
    let root = workspace_root();
    let spec = fs::read_to_string(root.join("spec/SPEC_0025_PR_REVIEW_PROCESS.md"))
        .expect("read SPEC_0025");
    let template = fs::read_to_string(root.join(".github/pull_request_template.md"))
        .expect("read PR template");

    let alignment = markdown_section(&spec, "PR Template Alignment")
        .expect("SPEC_0025 must define PR Template Alignment");
    let required_sections = alignment
        .lines()
        .filter(|line| line.starts_with("| §"))
        .map(|row| {
            row.split('|')
                .nth(2)
                .and_then(|cell| cell.trim().strip_prefix('"')?.strip_suffix('"'))
                .unwrap_or_else(|| panic!("missing quoted PR template heading in `{row}`"))
        })
        .collect::<Vec<_>>();
    assert!(
        !required_sections.is_empty(),
        "the alignment table has no rows"
    );
    let template_headings = template
        .lines()
        .filter_map(|line| line.strip_prefix("## "))
        .collect::<BTreeSet<_>>();
    let mut missing = Vec::new();
    for section in required_sections {
        if !template_headings.contains(section) {
            missing.push(format!("PR template missing section header `## {section}`"));
        }
    }
    for (heading, prompts) in [
        (
            "Testing",
            [
                "Tier 1 focused suites",
                "Tier 1 canary delta",
                "source of every parity number",
            ]
            .as_slice(),
        ),
        (
            "Reviewer Checklist",
            [
                "Landing revision (full SHA)",
                "`GATE_OK` from `cargo xtask verify gate --rev <tip> --coverage` for that SHA",
                "approving review for the same SHA",
            ]
            .as_slice(),
        ),
    ] {
        let section = markdown_section(&template, heading);
        for prompt in prompts {
            if !section.is_some_and(|section| section.contains(prompt)) {
                missing.push(format!(
                    "PR template `## {heading}` missing evidence prompt `{prompt}`"
                ));
            }
        }
    }

    // Size-budget fields must appear in both. SPEC_0025 §5 fenced block holds
    // the canonical list.
    let size_fields = [
        "production_lines_added",
        "production_lines_deleted",
        "test_lines_added",
        "test_lines_deleted",
        "public_items_added",
        "public_items_removed",
        "files_touched",
        "net_added_lines",
    ];
    for field in size_fields {
        if !spec.contains(field) {
            missing.push(format!("SPEC_0025 missing size-budget field `{field}`"));
        }
        if !template.contains(field) {
            missing.push(format!("PR template missing size-budget field `{field}`"));
        }
    }

    // PR template MUST cite SPEC_0025 as its rule source.
    if !template.contains("SPEC_0025") {
        missing.push("PR template missing reference to SPEC_0025".to_string());
    }
    // SPEC_0025 MUST cite the PR template as the canonical artifact.
    if !spec.contains(".github/pull_request_template.md") {
        missing.push("SPEC_0025 missing reference to .github/pull_request_template.md".to_string());
    }

    assert!(
        missing.is_empty(),
        "SPEC_0025 ↔ PR template are out of sync:\n  {}",
        missing.join("\n  "),
    );
}

#[test]
fn test_specs_have_required_status_marker() {
    // SPEC_0000 §"Required Sections": every spec must declare a parseable
    // Status. This catches specs that drop the marker during edits.
    let spec_dir = workspace_root().join("spec");
    let mut missing = Vec::new();

    for entry in fs::read_dir(&spec_dir).expect("read spec dir") {
        let entry = entry.expect("spec entry");
        let path = entry.path();
        if !path.is_file() {
            continue;
        }
        let Some(name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };
        if !name.starts_with("SPEC_") || !name.ends_with(".md") {
            continue;
        }
        let content = fs::read_to_string(&path).expect("read spec");
        if spec_status(&content).is_none() {
            missing.push(name.to_string());
        }
    }

    assert!(
        missing.is_empty(),
        "specs missing a Status marker (## Status + value, or **Status:** value): {missing:?}",
    );
}

/// Contract IDs identify rows, not prose mentions. Keep annexes unambiguous
/// even when the owning draft is not yet a release admission contract.
fn duplicate_contract_ids(text: &str, prefixes: &[&str]) -> Vec<String> {
    let mut first = BTreeMap::new();
    let mut duplicates = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let Some(cell) = line.strip_prefix('|') else {
            continue;
        };
        let id = cell
            .trim_start()
            .split(|c: char| c.is_whitespace() || c == ':' || c == '|')
            .next()
            .unwrap_or("");
        if !prefixes.iter().any(|prefix| id.starts_with(prefix)) {
            continue;
        }
        if let Some(previous) = first.insert(id, index + 1) {
            duplicates.push(format!("{id}: rows {previous} and {}", index + 1));
        }
    }
    duplicates
}

#[test]
fn annex_contract_ids_are_unique() {
    let spec = workspace_root().join("spec");
    for (name, prefixes) in [
        (
            "SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md",
            &["DAE-C", "SOLVE-C"][..],
        ),
        ("SPEC_0044_FMI_EXECUTION_CATALOG.md", &["ME-LSW-"][..]),
    ] {
        let text = fs::read_to_string(spec.join(name)).expect("read annex");
        let duplicates = duplicate_contract_ids(&text, prefixes);
        assert!(duplicates.is_empty(), "{name}: {duplicates:?}");
    }
    assert_eq!(
        duplicate_contract_ids(
            "| SOLVE-C01: first | X |\n| SOLVE-C01a | distinct |\n| SOLVE-C01 | duplicate |",
            &["SOLVE-C"],
        ),
        ["SOLVE-C01: rows 1 and 3"],
    );
}
