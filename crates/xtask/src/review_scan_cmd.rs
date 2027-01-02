mod file_budget;

use anyhow::{Context, Result, bail};
use clap::Args;
use proc_macro2::{Delimiter, TokenTree};
use serde::Serialize;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use walkdir::WalkDir;

#[derive(Debug, Args, Clone)]
pub(crate) struct ReviewScanArgs {
    /// Base git ref for the diff scan
    #[arg(long, default_value = "origin/main")]
    base: String,
    /// Head git ref for the diff scan
    #[arg(long, default_value = "HEAD")]
    head: String,
    /// Write JSON findings to this path instead of stdout
    #[arg(long)]
    out: Option<PathBuf>,
    /// Write a repo-wide audit summary for expect/HashMap/HashSet/f64::EPSILON usage
    #[arg(long)]
    audit_out: Option<PathBuf>,
    /// Exit non-zero if any high-severity finding is produced
    #[arg(long)]
    fail_on_high: bool,
    /// Exit non-zero on hard architectural boundary violations
    #[arg(long)]
    fail_on_forbidden: bool,
}

#[derive(Debug, Serialize, PartialEq, Eq)]
struct ReviewFinding {
    severity: &'static str,
    rule: &'static str,
    path: String,
    line: usize,
    excerpt: String,
}

#[derive(Debug, Default, Serialize, PartialEq, Eq)]
struct AuditMetrics {
    expect_calls: usize,
    hashmap_mentions: usize,
    hashset_mentions: usize,
    f64_epsilon_mentions: usize,
}

#[derive(Debug, Default, Serialize, PartialEq, Eq)]
struct ReviewAudit {
    totals: AuditMetrics,
    crates: BTreeMap<String, AuditMetrics>,
}

struct ReviewRule {
    id: &'static str,
    severity: &'static str,
    trigger: Trigger,
}

enum Trigger {
    Text(&'static [&'static str]),
    UnsafeBlock,
}

const REVIEW_RULES: &[ReviewRule] = &[
    ReviewRule {
        id: "silent-default",
        severity: "high",
        trigger: Trigger::Text(&["unwrap_or(0.0)", "unwrap_or_default()", "Value::UNDEFINED"]),
    },
    ReviewRule {
        id: "source-provenance",
        severity: "high",
        trigger: Trigger::Text(&["SourceId(0)", "Span::DUMMY"]),
    },
    ReviewRule {
        id: "panic-discipline",
        severity: "medium",
        trigger: Trigger::Text(&[
            concat!("panic", "!("),
            concat!("todo", "!("),
            concat!("unimplemented", "!("),
        ]),
    },
    ReviewRule {
        id: "unsafe-added",
        severity: "high",
        trigger: Trigger::UnsafeBlock,
    },
    ReviewRule {
        id: "expect-audit",
        severity: "medium",
        trigger: Trigger::Text(&[".expect("]),
    },
    ReviewRule {
        id: "unordered-collection-audit",
        severity: "low",
        trigger: Trigger::Text(&[
            "HashMap<",
            "HashSet<",
            "std::collections::HashMap",
            "std::collections::HashSet",
        ]),
    },
    ReviewRule {
        id: "float-epsilon-audit",
        severity: "low",
        trigger: Trigger::Text(&["f64::EPSILON"]),
    },
];

pub(crate) fn run(args: ReviewScanArgs, repo_root: &Path) -> Result<()> {
    let files = changed_rust_files(repo_root, &args.base, &args.head)?;
    let budget = file_budget::Budget::for_review(repo_root, &args.base, &args.head)?;
    let mut findings = budget.changes();
    findings.extend(scan_files(repo_root, &files, &budget)?);
    if let Some(out) = args.audit_out.as_ref() {
        write_audit(repo_root, out)?;
    }
    let json = serde_json::to_string_pretty(&findings)?;
    if let Some(out) = args.out {
        let path = if out.is_absolute() {
            out
        } else {
            repo_root.join(out)
        };
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("failed to create {}", parent.display()))?;
        }
        fs::write(&path, format!("{json}\n"))
            .with_context(|| format!("failed to write {}", path.display()))?;
        println!(
            "review scan wrote {} finding(s) to {}",
            findings.len(),
            path.display()
        );
    } else {
        println!("{json}");
    }
    if args.fail_on_high {
        let high_count = high_severity_count(&findings);
        if high_count > 0 {
            bail!("review scan found {high_count} high-severity finding(s)");
        }
    }
    if args.fail_on_forbidden {
        let forbidden_count = forbidden_finding_count(&findings);
        if forbidden_count > 0 {
            bail!("review scan found {forbidden_count} forbidden architecture finding(s)");
        }
    }
    Ok(())
}

fn write_audit(repo_root: &Path, out: &Path) -> Result<()> {
    let audit = build_repo_audit(repo_root)?;
    let path = if out.is_absolute() {
        out.to_path_buf()
    } else {
        repo_root.join(out)
    };
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)
            .with_context(|| format!("failed to create {}", parent.display()))?;
    }
    fs::write(
        &path,
        format!("{}\n", serde_json::to_string_pretty(&audit)?),
    )
    .with_context(|| format!("failed to write {}", path.display()))?;
    println!("review audit wrote {}", path.display());
    Ok(())
}

fn build_repo_audit(repo_root: &Path) -> Result<ReviewAudit> {
    let mut audit = ReviewAudit::default();
    for entry in WalkDir::new(repo_root)
        .into_iter()
        .filter_map(|entry| entry.ok())
    {
        let path = entry.path();
        if !path.is_file() || path.extension().and_then(|ext| ext.to_str()) != Some("rs") {
            continue;
        }
        let rel = path
            .strip_prefix(repo_root)
            .unwrap_or(path)
            .to_string_lossy()
            .replace('\\', "/");
        if !is_line_count_checked_rust_source(&rel) {
            continue;
        }
        let content = fs::read_to_string(path)
            .with_context(|| format!("failed to read {}", path.display()))?;
        let metrics = audit_metrics_for_content(&content);
        add_audit_metrics(&mut audit.totals, &metrics);
        add_audit_metrics(
            audit.crates.entry(crate_key_for_path(&rel)).or_default(),
            &metrics,
        );
    }
    Ok(audit)
}

// Number before filtering so both reports refer to the original source.
fn review_lines(content: &str) -> impl Iterator<Item = (usize, &str)> {
    content
        .lines()
        .enumerate()
        .filter(|(_, line)| !line.trim_start().starts_with("//"))
        .map(|(index, line)| (index + 1, line))
}

fn audit_metrics_for_content(content: &str) -> AuditMetrics {
    let mut metrics = AuditMetrics::default();
    for (_, line) in review_lines(content) {
        metrics.expect_calls += line.matches(".expect(").count();
        metrics.hashmap_mentions += line.matches("HashMap").count();
        metrics.hashset_mentions += line.matches("HashSet").count();
        metrics.f64_epsilon_mentions += line.matches("f64::EPSILON").count();
    }
    metrics
}

fn add_audit_metrics(total: &mut AuditMetrics, next: &AuditMetrics) {
    total.expect_calls += next.expect_calls;
    total.hashmap_mentions += next.hashmap_mentions;
    total.hashset_mentions += next.hashset_mentions;
    total.f64_epsilon_mentions += next.f64_epsilon_mentions;
}

fn crate_key_for_path(path: &str) -> String {
    let mut parts = path.split('/');
    if parts.next() == Some("crates")
        && let Some(crate_name) = parts.next()
    {
        return crate_name.to_string();
    }
    "workspace".to_string()
}

fn high_severity_count(findings: &[ReviewFinding]) -> usize {
    findings
        .iter()
        .filter(|finding| finding.severity == "high")
        .count()
}

fn forbidden_finding_count(findings: &[ReviewFinding]) -> usize {
    findings
        .iter()
        .filter(|finding| is_forbidden_finding(finding))
        .count()
}

fn is_forbidden_finding(finding: &ReviewFinding) -> bool {
    match finding.rule {
        "boundary-target-encoder"
        | "boundary-eval-dae-backend"
        | "boundary-ir-behavior"
        | "file-size-hard-limit"
        | "file-size-ceiling-growth" => true,
        "unsafe-added" => !is_allowed_unsafe_boundary_path(&finding.path),
        _ => false,
    }
}

fn is_allowed_unsafe_boundary_path(path: &str) -> bool {
    path.starts_with("crates/rumoca-exec-cranelift/")
        || path.starts_with("crates/rumoca-allocator/")
        || path.starts_with("crates/rumoca-exec-mlir/")
        || path.starts_with("crates/rumoca-exec-cuda/")
        || path.starts_with("crates/rumoca-exec-wasm/")
        || path == "crates/rumoca-sim/src/scheduled_sim/executor.rs"
}

fn changed_rust_files(repo_root: &Path, base: &str, head: &str) -> Result<Vec<PathBuf>> {
    let output = Command::new("git")
        .args(["diff", "--name-only", "--diff-filter=ACMR"])
        .arg(format!("{base}...{head}"))
        .current_dir(repo_root)
        .output()
        .with_context(|| "failed to run git diff for review scan")?;
    if !output.status.success() {
        bail!(
            "git diff failed for {base}...{head}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
    Ok(String::from_utf8_lossy(&output.stdout)
        .lines()
        // Third-party sources in vendor/ are outside the project architecture gates.
        .filter(|line| !line.starts_with("vendor/"))
        .filter(|line| line.ends_with(".rs") || line.ends_with("Cargo.toml"))
        .map(PathBuf::from)
        .collect())
}

fn scan_files(
    repo_root: &Path,
    files: &[PathBuf],
    budget: &file_budget::Budget,
) -> Result<Vec<ReviewFinding>> {
    let mut findings = Vec::new();
    for rel_path in files {
        let path = repo_root.join(rel_path);
        let content = fs::read_to_string(&path)
            .with_context(|| format!("failed to read {}", path.display()))?;
        let name = rel_path.to_string_lossy().replace('\\', "/");
        findings.extend(scan_content(&name, &content)?);
        findings.extend(scan_file_size(&name, &content, budget.ceiling(&name)));
    }
    Ok(findings)
}

fn unsafe_block_lines(path: &str, content: &str) -> Result<Vec<usize>> {
    if !path.ends_with(".rs") || !content.contains("unsafe") {
        return Ok(Vec::new());
    }
    let blocks = crate::rust_source::matching_groups(
        content,
        Delimiter::Brace,
        |prefix, _| matches!(prefix, TokenTree::Ident(ident) if ident == "unsafe"),
    )
    .with_context(|| format!("review unsafe blocks in {path}"))?;
    Ok(blocks.into_iter().map(|(line, _)| line).collect())
}

fn scan_content(path: &str, content: &str) -> Result<Vec<ReviewFinding>> {
    let blocks = unsafe_block_lines(path, content)?;
    let mut findings = Vec::new();
    for (number, line) in review_lines(content) {
        let mut report = |severity, rule| {
            findings.push(ReviewFinding {
                severity,
                rule,
                path: path.to_string(),
                line: number,
                excerpt: line.trim().to_string(),
            });
        };
        for rule in REVIEW_RULES {
            let triggered = match rule.trigger {
                Trigger::Text(needles) => needles.iter().any(|needle| line.contains(needle)),
                Trigger::UnsafeBlock => blocks.binary_search(&number).is_ok(),
            };
            if triggered {
                report(rule.severity, rule.id);
            }
        }
        if line_trips_target_encoder_boundary(path, line) {
            report("high", "boundary-target-encoder");
        }
        if line_trips_eval_dae_backend_boundary(path, line) {
            report("high", "boundary-eval-dae-backend");
        }
        if line_trips_facade_export_boundary(path, line) {
            report("medium", "boundary-facade-export");
        }
        if line_trips_ir_behavior_boundary(path, line) {
            report("high", "boundary-ir-behavior");
        }
    }
    Ok(findings)
}

fn scan_file_size(path: &str, content: &str, ceiling: Option<usize>) -> Vec<ReviewFinding> {
    if !path.ends_with(".rs")
        || !is_line_count_checked_rust_source(path)
        || is_test_rust_source(path)
    {
        return Vec::new();
    }
    let line_count = content.lines().count();
    let (severity, rule) = if line_count > 2000 {
        if ceiling == Some(line_count) && has_spec_0021_file_size_exception(content) {
            return Vec::new();
        }
        ("high", "file-size-hard-limit")
    } else if line_count >= 1800 {
        ("low", "file-size-near-limit")
    } else {
        return Vec::new();
    };
    vec![ReviewFinding {
        severity,
        rule,
        path: path.to_string(),
        line: 1,
        excerpt: format!("{line_count} lines"),
    }]
}

fn is_line_count_checked_rust_source(path: &str) -> bool {
    !path.contains("/generated/")
}

fn is_test_rust_source(path: &str) -> bool {
    path.contains("/tests/") || path.ends_with("/tests.rs") || path.ends_with("_tests.rs")
}

fn has_spec_0021_file_size_exception(content: &str) -> bool {
    content.contains("SPEC_0021") && content.contains("file-size") && content.contains("split plan")
}

fn line_trips_target_encoder_boundary(path: &str, line: &str) -> bool {
    path.starts_with("crates/rumoca-phase-")
        && !path.starts_with("crates/rumoca-phase-codegen/")
        && (line.contains("wasm_encoder")
            || line.contains("wasm-encoder")
            || line.contains("cranelift")
            || line.contains("inkwell"))
}

fn line_trips_eval_dae_backend_boundary(path: &str, line: &str) -> bool {
    let is_backend_or_runtime = path.starts_with("crates/rumoca-exec-")
        || path.starts_with("crates/rumoca-solver")
        || path.starts_with("crates/rumoca-sim/");
    is_backend_or_runtime && line.contains("rumoca-eval-dae")
}

fn line_trips_facade_export_boundary(path: &str, line: &str) -> bool {
    let trimmed = line.trim_start();
    let is_cross_crate_export =
        trimmed.starts_with("pub use rumoca_") || cross_crate_pub_type_alias(trimmed);
    is_cross_crate_export && !is_allowed_facade_path(path)
}

fn cross_crate_pub_type_alias(trimmed: &str) -> bool {
    if !trimmed.starts_with("pub type ") {
        return false;
    }
    trimmed
        .split_once('=')
        .is_some_and(|(_, rhs)| rhs.trim_start().starts_with("rumoca_"))
}

fn is_allowed_facade_path(path: &str) -> bool {
    matches!(
        path,
        "crates/rumoca-compile/src/lib.rs"
            | "crates/rumoca-sim/src/lib.rs"
            | "crates/rumoca-codec/src/lib.rs"
    )
}

fn line_trips_ir_behavior_boundary(path: &str, line: &str) -> bool {
    if !path.starts_with("crates/rumoca-ir-") {
        return false;
    }
    let trimmed = line.trim_start();
    trimmed.starts_with("use rumoca_phase_")
        || trimmed.starts_with("use rumoca_eval_")
        || trimmed.starts_with("pub fn eval")
        || trimmed.starts_with("pub fn lower")
        || trimmed.starts_with("fn eval")
        || trimmed.starts_with("fn lower")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unsafe_blocks_follow_rust_tokens_including_macros_and_split_lines() {
        let text = r##"const LABEL: &str = "unsafe {";
const EXAMPLE: &str = r#"
unsafe { }
"#;
fn block() {
    /* nested /* unsafe { */ comment */ unsafe/* gap */{}
    let _ = "str"; // unsafe {
    unsafe
    { }
}
macro_rules! example { () => { unsafe{} } }
fn twice() { unsafe {} unsafe {} }
"##;
        let findings = scan_content("crates/example/src/lib.rs", text).unwrap();
        assert_eq!(
            findings.iter().map(|f| f.line).collect::<Vec<_>>(),
            [6, 8, 11, 12]
        );
        assert_eq!(forbidden_finding_count(&findings), 4);
        let allowed = scan_content("crates/rumoca-allocator/src/lib.rs", text).unwrap();
        assert_eq!(high_severity_count(&allowed), 4);
        assert_eq!(forbidden_finding_count(&allowed), 0);
        assert!(scan_content("bad.rs", "fn f() { unsafe {").is_err());
    }

    #[test]
    fn scan_content_reports_review_gate_needles() {
        let findings = scan_content(
            "crates/example/src/lib.rs",
            r#"
fn f(value: Option<f64>) -> f64 {
    value.unwrap_or(0.0)
}
fn g() {
    panic!("bad");
}
"#,
        )
        .unwrap();

        assert_eq!(findings.len(), 2);
        assert_eq!(findings[0].rule, "silent-default");
        assert_eq!(findings[0].line, 3);
        assert_eq!(findings[1].rule, "panic-discipline");
    }

    #[test]
    fn changed_lines_report_each_rule_once_but_audit_counts_occurrences() {
        let line = "a.expect(\"one\"); b.expect(\"two\"); f64::EPSILON;";
        let source = format!("  // {line}\r\n\r\n  {line}  ");
        let findings = scan_content("crates/example/src/lib.rs", &source).unwrap();
        assert_eq!(findings.len(), 2);
        assert_eq!(findings[0].rule, "expect-audit");
        assert_eq!(findings[1].rule, "float-epsilon-audit");
        for finding in findings {
            assert_eq!(finding.line, 3);
            assert_eq!(finding.excerpt, line);
        }
        let metrics = audit_metrics_for_content(&source);
        assert_eq!(metrics.expect_calls, 2);
        assert_eq!(metrics.f64_epsilon_mentions, 1);
    }

    #[test]
    fn scan_content_reports_boundary_needles() {
        let phase_findings = scan_content(
            "crates/rumoca-phase-solve/Cargo.toml",
            r#"
[dependencies]
wasm-encoder = "0.0"
"#,
        )
        .unwrap();
        assert!(
            phase_findings
                .iter()
                .any(|finding| finding.rule == "boundary-target-encoder")
        );

        let backend_findings = scan_content(
            "crates/rumoca-exec-cranelift/Cargo.toml",
            r#"
[dependencies]
rumoca-eval-dae = { workspace = true }
"#,
        )
        .unwrap();
        assert!(
            backend_findings
                .iter()
                .any(|finding| finding.rule == "boundary-eval-dae-backend")
        );

        let export_findings = scan_content(
            "crates/rumoca-phase-solve/src/lib.rs",
            "pub use rumoca_phase_dae::lower;",
        )
        .unwrap();
        assert!(
            export_findings
                .iter()
                .any(|finding| finding.rule == "boundary-facade-export")
        );

        let ir_findings = scan_content(
            "crates/rumoca-ir-dae/src/lib.rs",
            "pub fn lower_expression() {}",
        )
        .unwrap();
        assert!(
            ir_findings
                .iter()
                .any(|finding| finding.rule == "boundary-ir-behavior")
        );
    }

    #[test]
    fn scan_file_size_reports_near_and_hard_limits() {
        let near = scan_file_size("crates/example/src/lib.rs", &"x\n".repeat(1800), None);
        assert_eq!(near[0].rule, "file-size-near-limit");
        assert_eq!(near[0].severity, "low");

        let hard = scan_file_size("crates/example/src/lib.rs", &"x\n".repeat(2001), None);
        assert_eq!(hard[0].rule, "file-size-hard-limit");
        assert_eq!(hard[0].severity, "high");

        let test_file = scan_file_size("crates/example/src/tests.rs", &"x\n".repeat(2001), None);
        assert!(test_file.is_empty());

        let planned = format!(
            "// SPEC_0021 file-size exception; split plan: extract helpers\n{}",
            "x\n".repeat(2000)
        );
        let path = "crates/example/src/lib.rs";
        assert!(scan_file_size(path, &planned, Some(2001)).is_empty());
        for ceiling in [None, Some(2000), Some(2002)] {
            assert_eq!(
                scan_file_size(path, &planned, ceiling)[0].rule,
                "file-size-hard-limit"
            );
        }
        assert_eq!(
            scan_file_size(path, &"x\n".repeat(2001), Some(2001))[0].rule,
            "file-size-hard-limit"
        );

        let generated_file = scan_file_size(
            "crates/example/src/generated/parser.rs",
            &"x\n".repeat(2001),
            None,
        );
        assert!(generated_file.is_empty());
    }

    #[test]
    fn scan_content_reports_float_epsilon_audit_needles() {
        let findings = scan_content(
            "crates/example/src/lib.rs",
            r#"
fn nearly_zero(value: f64) -> bool {
    value.abs() <= f64::EPSILON
}
"#,
        )
        .unwrap();

        assert_eq!(findings.len(), 1);
        assert_eq!(findings[0].rule, "float-epsilon-audit");
        assert_eq!(findings[0].severity, "low");
    }

    #[test]
    fn high_severity_count_is_distinguishable_from_low_findings() {
        let findings = vec![
            ReviewFinding {
                severity: "low",
                rule: "file-size-near-limit",
                path: "crates/example/src/lib.rs".to_string(),
                line: 1,
                excerpt: "1800 lines".to_string(),
            },
            ReviewFinding {
                severity: "high",
                rule: "boundary-ir-behavior",
                path: "crates/rumoca-ir-dae/src/lib.rs".to_string(),
                line: 2,
                excerpt: "pub fn lower_expression() {}".to_string(),
            },
        ];

        assert_eq!(high_severity_count(&findings), 1);
        assert_eq!(forbidden_finding_count(&findings), 1);
    }

    #[test]
    fn unsafe_in_execution_boundary_is_audit_not_forbidden() {
        let findings = vec![
            ReviewFinding {
                severity: "high",
                rule: "unsafe-added",
                path: "crates/rumoca-exec-mlir/src/compile.rs".to_string(),
                line: 1,
                excerpt: concat!("let lib = unsafe", " { load() };").to_string(),
            },
            ReviewFinding {
                severity: "high",
                rule: "unsafe-added",
                path: "crates/rumoca-exec-cranelift/src/emit.rs".to_string(),
                line: 2,
                excerpt: concat!("unsafe", " { jit() }").to_string(),
            },
            ReviewFinding {
                severity: "high",
                rule: "unsafe-added",
                path: "crates/rumoca-allocator/src/lib.rs".to_string(),
                line: 3,
                excerpt: concat!("unsafe", " { MiMalloc.alloc(layout) }").to_string(),
            },
        ];

        assert_eq!(high_severity_count(&findings), 3);
        assert_eq!(forbidden_finding_count(&findings), 0);
    }

    #[test]
    fn unsafe_outside_execution_boundary_is_forbidden() {
        let findings = vec![ReviewFinding {
            severity: "high",
            rule: "unsafe-added",
            path: "crates/rumoca-phase-dae/src/lib.rs".to_string(),
            line: 1,
            excerpt: concat!("unsafe", " { unreachable_unchecked() }").to_string(),
        }];

        assert_eq!(forbidden_finding_count(&findings), 1);
    }

    #[test]
    fn audit_metrics_count_review_risk_needles() {
        let metrics = audit_metrics_for_content(
            r#"
use std::collections::{HashMap, HashSet};

fn demo(value: Option<f64>) {
    let _ = value.expect("present");
    let _ = f64::EPSILON;
}
"#,
        );

        assert_eq!(metrics.expect_calls, 1);
        assert_eq!(metrics.hashmap_mentions, 1);
        assert_eq!(metrics.hashset_mentions, 1);
        assert_eq!(metrics.f64_epsilon_mentions, 1);
        assert_eq!(
            crate_key_for_path("crates/rumoca-phase-dae/src/lib.rs"),
            "rumoca-phase-dae"
        );
    }
}
