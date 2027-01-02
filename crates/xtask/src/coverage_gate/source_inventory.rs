//! Source-side inventory joins actual LLVM coverage records, including executed
//! and unexecuted instances. Absence from LLVM output is not a zero-count row
//! and must never be mistaken for execution.
use super::AddedLines;
use anyhow::{Context, Result, ensure};
use proc_macro2::{Delimiter, LineColumn, TokenTree};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{collections::BTreeMap, fs, path::Path, process::Command};
use syn::{Attribute, Meta, Signature, Visibility, spanned::Spanned, visit::Visit};

#[derive(Debug, Serialize, Deserialize, PartialEq, Eq)]
pub(super) struct Measurement {
    pub(super) file: String,
    pub(super) line: usize,
    pub(super) column: usize,
    pub(super) symbol: String,
    pub(super) executions: u64,
}

#[derive(Debug, Serialize, Deserialize)]
pub(super) struct Scope {
    pub(super) feature_args: Vec<String>,
    pub(super) host: String,
    pub(super) source_commit: Option<String>,
    pub(super) full_workspace: bool,
    pub(super) runbook_sha256: String,
    pub(super) cfg: Vec<String>,
    /// Cargo-resolved package features for the requested host/feature set.
    pub(super) packages: BTreeMap<String, Vec<String>>,
    /// Exact full LLVM export digest from which measurements were projected.
    pub(super) full_sha256: String,
    pub(super) summary_sha256: String,
}

#[derive(Debug, Serialize, Deserialize)]
pub(super) struct Inventory {
    pub(super) scope: Scope,
    pub(super) measurements: Vec<Measurement>,
}

pub(super) fn digest(path: &Path) -> Result<String> {
    use sha2::{Digest, Sha256};
    use std::io::Read;
    let mut reader = fs::File::open(path)?;
    let mut sha = Sha256::new();
    let mut bytes = [0_u8; 64 * 1024];
    loop {
        let size = reader.read(&mut bytes)?;
        if size == 0 {
            break;
        }
        sha.update(&bytes[..size]);
    }
    Ok(format!("{:x}", sha.finalize()))
}

fn capture(root: &Path, program: &str, args: &[&str]) -> Result<String> {
    super::super::run_capture({
        let mut command = Command::new(program);
        command.current_dir(root).args(args);
        command
    })
}

fn configured_scope(root: &Path, output: &Path) -> Result<Scope> {
    let rust = capture(root, "rustc", &["-vV"])?;
    let host = rust
        .lines()
        .find_map(|line| line.strip_prefix("host: "))
        .context("rustc host missing")?
        .to_string();
    let cfg = capture(root, "rustc", &["--print", "cfg", "--target", &host])?
        .lines()
        .map(str::to_string)
        .collect();
    let runbook = output.join("coverage-commands.txt");
    let commands = fs::read_to_string(&runbook)
        .context("coverage runbook missing; run instrumented workspace tests before report")?;
    let feature_args = crate::test_cmd::COVERAGE_TEST_FEATURES;
    let full_workspace = commands.lines().any(|line| {
        line.starts_with("cargo llvm-cov")
            && line.split_whitespace().any(|arg| arg == "--workspace")
            && line.split_whitespace().any(|arg| arg == "--tests")
            && feature_args
                .iter()
                .all(|arg| line.split_whitespace().any(|actual| actual == *arg))
    });
    let source_commit = capture(root, "git", &["rev-parse", "HEAD"])
        .ok()
        .map(|sha| sha.trim().to_string());

    let packages = profile_packages(root, &host)?;
    Ok(Scope {
        feature_args: feature_args.iter().map(ToString::to_string).collect(),
        host,
        source_commit,
        full_workspace,
        runbook_sha256: digest(&runbook)?,
        cfg,
        packages,
        full_sha256: digest(&output.join("workspace-full.json"))?,
        summary_sha256: digest(&output.join("workspace-summary.json"))?,
    })
}

fn profile_packages(root: &Path, host: &str) -> Result<BTreeMap<String, Vec<String>>> {
    let mut args = vec![
        "metadata",
        "--locked",
        "--format-version",
        "1",
        "--filter-platform",
        host,
    ];
    args.extend_from_slice(crate::test_cmd::COVERAGE_TEST_FEATURES);
    let metadata: Value = serde_json::from_str(&capture(root, "cargo", &args)?)?;
    resolve_package_features(root, &metadata)
}

fn resolve_package_features(
    root: &Path,
    metadata: &Value,
) -> Result<BTreeMap<String, Vec<String>>> {
    let members = metadata["workspace_members"]
        .as_array()
        .context("metadata workspace members missing")?;
    let packages = metadata["packages"]
        .as_array()
        .context("metadata packages missing")?;
    let nodes = metadata["resolve"]["nodes"]
        .as_array()
        .context("metadata resolution missing")?;
    let mut result = BTreeMap::new();
    for package in packages.iter().filter(|p| members.contains(&p["id"])) {
        let manifest = Path::new(
            package["manifest_path"]
                .as_str()
                .context("manifest path missing")?,
        );
        let relative = manifest
            .parent()
            .context("manifest parent missing")?
            .strip_prefix(root)?;
        let node = nodes
            .iter()
            .find(|n| n["id"] == package["id"])
            .context("package resolution missing")?;
        let features = serde_json::from_value(node["features"].clone())?;
        result.insert(relative.to_string_lossy().replace('\\', "/"), features);
    }
    Ok(result)
}

pub(crate) fn write_inventory(root: &Path, output: &Path, full: &Value) -> Result<()> {
    let scope = configured_scope(root, output)?;
    let measurements = project_llvm(root, full)?;
    let inventory = Inventory {
        scope,
        measurements,
    };
    fs::write(
        output.join("coverage-instrumentation.json"),
        serde_json::to_vec(&inventory)?,
    )?;
    Ok(())
}

fn verify_workspace(root: &Path, inventory: &Inventory) -> Result<()> {
    let members = crate::workspace_package_infos(root)?;
    let expected = members
        .iter()
        .map(|info| info.root_prefix.trim_end_matches('/'))
        .collect::<std::collections::BTreeSet<_>>();
    let actual = inventory
        .scope
        .packages
        .keys()
        .map(String::as_str)
        .collect::<std::collections::BTreeSet<_>>();
    ensure!(
        !expected.is_empty() && expected == actual,
        "coverage package inventory differs from workspace: {:?}",
        expected.symmetric_difference(&actual).collect::<Vec<_>>()
    );
    ensure!(
        inventory.measurements.iter().any(|m| m.executions > 0
            && m.line > 0
            && !m.symbol.is_empty()
            && m.file.starts_with("crates/")),
        "coverage inventory lacks executed Rust functions"
    );
    Ok(())
}

fn full_runbook(output: &Path) -> Result<()> {
    let contents = fs::read_to_string(output.join("coverage-commands.txt"))?;
    let actual = contents
        .lines()
        .filter(|s| !s.is_empty() && !s.starts_with('#'))
        .collect::<Vec<_>>();
    let matches = [false, true].into_iter().any(|timings| {
        let args = crate::coverage_run_cmd::cargo_args(&crate::CoverageRunArgs {
            packages: vec![],
            no_clean: false,
            timings,
        });
        args.clean
            .iter()
            .chain([&args.test, &args.full_report, &args.summary_report])
            .map(|cmd| format!("cargo {}", cmd.join(" ")))
            .eq(actual.iter().copied())
    });
    ensure!(
        matches,
        "coverage runbook differs from a clean complete workspace measurement"
    );
    Ok(())
}

pub(super) fn verify_qualified_profile(
    root: &Path,
    candidates: &Path,
    inventory: &Inventory,
    commit: &str,
) -> Result<()> {
    full_runbook(candidates.parent().context("coverage directory")?)?;
    let payload = super::read_json(candidates)?;
    let rows = payload["packages"]
        .as_array()
        .context("coverage candidate package inventory")?;
    let names = rows
        .iter()
        .map(|r| {
            r["package"]
                .as_str()
                .context("missing candidate package name")
        })
        .collect::<Result<std::collections::BTreeSet<_>>>()?;
    let packages = crate::workspace_package_infos(root)?;
    ensure!(
        names.len() == rows.len()
            && names.len() == packages.len()
            && packages.iter().all(|p| names.contains(p.name.as_str())),
        "coverage report does not include the complete package inventory"
    );

    let mut revision = xtask::git_at(root);
    revision.args(["rev-parse", "HEAD"]);
    ensure!(
        crate::run_capture(revision)?.trim() == commit,
        "coverage promotion requires the exact measured checkout"
    );
    let mut state = xtask::git_at(root);
    state.args([
        "status",
        "--porcelain",
        "--untracked-files=all",
        "--",
        "Cargo.toml",
        "Cargo.lock",
        "crates",
        "rust-toolchain.toml",
        ".cargo",
    ]);
    ensure!(
        crate::run_capture(state)?.is_empty(),
        "coverage source differs from measured checkout"
    );
    let scope = &inventory.scope;
    ensure!(
        scope.feature_args == crate::test_cmd::COVERAGE_TEST_FEATURES
            && !scope.host.is_empty()
            && !scope.cfg.is_empty()
            && scope.full_sha256.len() == 64
            && scope
                .full_sha256
                .bytes()
                .all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
            && scope.full_sha256.bytes().any(|b| b != b'0'),
        "coverage profile evidence incomplete"
    );
    // Resolve the producer's host profile, even on a different local host.
    let expected = profile_packages(root, &scope.host)?;
    ensure!(
        scope.packages == expected,
        "coverage feature resolution differs from the recorded profile"
    );
    Ok(())
}

pub(super) fn read_inventory(root: &Path, path: &Path) -> Result<Inventory> {
    let inventory: Inventory = serde_json::from_slice(&fs::read(path)?)?;
    let directory = path
        .parent()
        .context("instrumentation manifest directory missing")?;
    ensure!(
        inventory.scope.full_workspace,
        "coverage qualification requires a complete instrumented workspace run"
    );
    ensure!(
        inventory.scope.summary_sha256 == digest(&directory.join("workspace-summary.json"))?,
        "coverage summary is not bound to instrumentation manifest"
    );
    // The full export can be large; if retained, also verify its binding.
    let runbook = directory.join("coverage-commands.txt");
    if runbook.is_file() {
        ensure!(
            inventory.scope.runbook_sha256 == digest(&runbook)?,
            "coverage runbook changed after projection"
        );
    }
    let full = directory.join("workspace-full.json");
    if full.is_file() {
        ensure!(
            inventory.scope.full_sha256 == digest(&full)?,
            "full coverage export changed after projection"
        );
    }
    verify_workspace(root, &inventory)?;
    Ok(inventory)
}

pub(super) fn project_llvm(root: &Path, full: &Value) -> Result<Vec<Measurement>> {
    let data = full["data"]
        .as_array()
        .context("LLVM coverage data missing")?;
    let mut result = Vec::new();
    for entry in data {
        let functions = entry["functions"]
            .as_array()
            .context("LLVM coverage functions missing")?;
        for function in functions {
            if let Some(measurement) = project_function(root, function)? {
                result.push(measurement);
            }
        }
    }
    Ok(result)
}

fn project_function(root: &Path, function: &Value) -> Result<Option<Measurement>> {
    let raw = function["name"]
        .as_str()
        .context("LLVM function name missing")?;
    let symbol = super::super::demangle_cov_function_name(raw);
    if super::is_closure(&symbol) {
        return Ok(None);
    }
    let filenames = function["filenames"]
        .as_array()
        .context("LLVM filenames missing")?;
    let first = function["regions"]
        .as_array()
        .and_then(|r| r.first())
        .context("LLVM function region missing")?;
    let index = first[5]
        .as_u64()
        .context("LLVM region filename index missing")? as usize;
    let file = filenames
        .get(index)
        .and_then(Value::as_str)
        .context("LLVM region filename unknown")?;
    let relative = Path::new(file);
    let relative = relative.strip_prefix(root).unwrap_or(relative);
    if !relative.starts_with("crates") {
        return Ok(None);
    }
    Ok(Some(Measurement {
        file: relative.to_string_lossy().replace('\\', "/"),
        line: first[0].as_u64().context("LLVM region line missing")? as usize,
        column: first[1].as_u64().context("LLVM region column missing")? as usize,
        symbol,
        executions: function["count"]
            .as_u64()
            .context("LLVM function count missing")?,
    }))
}

#[derive(Debug)]
struct SourceFunction {
    name: String,
    start: LineColumn,
    signature_end: LineColumn,
    conditions: Vec<String>,
    exempt: bool,
    exemption_documented: bool,
}

#[derive(Default)]
struct Functions {
    items: Vec<SourceFunction>,
    conditions: Vec<String>,
}

impl Functions {
    fn record(&mut self, visibility: Option<&Visibility>, sig: &Signature, attrs: &[Attribute]) {
        let mut conditions = self.conditions.clone();
        conditions.extend(cfg_conditions(attrs));
        let start = match visibility {
            Some(visibility) if !matches!(visibility, Visibility::Inherited) => {
                visibility.span().start()
            }
            _ => sig.span().start(),
        };
        self.items.push(SourceFunction {
            name: sig.ident.to_string(),
            start,
            signature_end: sig.span().end(),
            conditions,
            exempt: attrs.iter().any(|attr| {
                matches!(attr.style, syn::AttrStyle::Outer) && is_explicit_exemption(&attr.meta)
            }),
            exemption_documented: attrs
                .iter()
                .filter_map(|attr| {
                    let Meta::NameValue(pair) = &attr.meta else {
                        return None;
                    };
                    if !pair.path.is_ident("doc") {
                        return None;
                    }
                    let syn::Expr::Lit(expr) = &pair.value else {
                        return None;
                    };
                    let syn::Lit::Str(text) = &expr.lit else {
                        return None;
                    };
                    Some(text.value())
                })
                .collect::<Vec<_>>()
                .join(" ")
                .to_ascii_lowercase()
                .contains("coverage exemption:"),
        });
    }

    fn in_attrs(&mut self, attrs: &[Attribute], visit: impl FnOnce(&mut Self)) {
        let old = self.conditions.len();
        self.conditions.extend(cfg_conditions(attrs));
        visit(self);
        self.conditions.truncate(old);
    }
}

impl<'ast> Visit<'ast> for Functions {
    fn visit_item_fn(&mut self, item: &'ast syn::ItemFn) {
        self.record(Some(&item.vis), &item.sig, &item.attrs);
        self.in_attrs(&item.attrs, |this| syn::visit::visit_item_fn(this, item));
    }
    fn visit_impl_item_fn(&mut self, item: &'ast syn::ImplItemFn) {
        self.record(Some(&item.vis), &item.sig, &item.attrs);
        self.in_attrs(&item.attrs, |this| {
            syn::visit::visit_impl_item_fn(this, item)
        });
    }
    fn visit_trait_item_fn(&mut self, item: &'ast syn::TraitItemFn) {
        if item.default.is_some() {
            self.record(None, &item.sig, &item.attrs);
        }
        self.in_attrs(&item.attrs, |this| {
            syn::visit::visit_trait_item_fn(this, item)
        });
    }
    fn visit_item_mod(&mut self, item: &'ast syn::ItemMod) {
        self.in_attrs(&item.attrs, |this| syn::visit::visit_item_mod(this, item));
    }
    fn visit_item_impl(&mut self, item: &'ast syn::ItemImpl) {
        self.in_attrs(&item.attrs, |this| syn::visit::visit_item_impl(this, item));
    }
    fn visit_item_trait(&mut self, item: &'ast syn::ItemTrait) {
        self.in_attrs(&item.attrs, |this| syn::visit::visit_item_trait(this, item));
    }
}

fn cfg_conditions(attrs: &[Attribute]) -> impl Iterator<Item = String> + '_ {
    attrs.iter().filter_map(|attr| match &attr.meta {
        Meta::List(list) if list.path.is_ident("cfg") || list.path.is_ident("cfg_attr") => {
            Some(format!("{}({})", list.path.get_ident()?, list.tokens))
        }
        _ => None,
    })
}

// SPEC_0025 §4 permits only this direct cfg_attr. Recursing into a
// conditional wrapper would incorrectly grant an unconditional exemption.
fn is_explicit_exemption(meta: &Meta) -> bool {
    let Meta::List(list) = meta else {
        return false;
    };
    if !list.path.is_ident("cfg_attr") || !matches!(list.delimiter, syn::MacroDelimiter::Paren(_)) {
        return false;
    }
    let Ok(args) =
        list.parse_args_with(syn::punctuated::Punctuated::<Meta, syn::Token![,]>::parse_terminated)
    else {
        return false;
    };
    if args.len() != 2
        || args.trailing_punct()
        || !args[0].path().is_ident("coverage_nightly")
        || !matches!(args[0], Meta::Path(_))
    {
        return false;
    }
    matches!(&args[1], Meta::List(marker)
        if marker.path.is_ident("coverage")
        && matches!(marker.delimiter, syn::MacroDelimiter::Paren(_))
        && marker.parse_args::<syn::Ident>().is_ok_and(|id| id == "off"))
}

// A change can touch only the middle of an attribute, leaving the function
// signature untouched. Include macro bodies and out-of-package Rust sources
// in the report without admitting them as measured function declarations.
fn exemption_lines(text: &str, added: &[(u64, u64)]) -> Result<Vec<usize>> {
    if !text.contains("coverage_nightly") {
        return Ok(Vec::new());
    }
    let markers =
        crate::rust_source::matching_groups(text, Delimiter::Bracket, |prefix, group| {
            matches!(prefix, TokenTree::Punct(p) if p.as_char() == '#')
                && syn::parse2::<Meta>(group.stream())
                    .is_ok_and(|meta| is_explicit_exemption(&meta))
        })?;
    Ok(markers
        .into_iter()
        .filter_map(|(start, end)| {
            added
                .iter()
                .any(|&(a, b)| a <= end as u64 && start as u64 <= b)
                .then_some(start)
        })
        .collect())
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum State {
    Executed,
    Zero,
    Uninstrumented,
    ConditionalUninstrumented,
    OutsideConfiguredScope,
    ExplicitExemption,
    UndocumentedExemption,
}

impl State {
    pub(super) fn lacks_evidence(&self) -> bool {
        match self {
            Self::Executed | Self::ExplicitExemption => false,
            Self::Zero
            | Self::Uninstrumented
            | Self::ConditionalUninstrumented
            | Self::OutsideConfiguredScope
            | Self::UndocumentedExemption => true,
        }
    }
}

#[derive(Debug)]
pub(super) struct Finding {
    pub(super) file: String,
    pub(super) line: usize,
    pub(super) name: String,
    pub(super) conditions: Vec<String>,
    pub(super) state: State,
}

fn symbol_matches(symbol: &str, source: &str) -> bool {
    let source = source.strip_prefix("r#").unwrap_or(source);
    // Generic instantiation names may end in a nested type path, rather than
    // the function's own path component. Location disambiguates declarations.
    super::super::extract_symbol_name(symbol).as_deref() == Some(source)
        || symbol.ends_with(&format!("::{source}"))
        || symbol.contains(&format!("::{source}::<"))
}

fn contains_declaration(m: &Measurement, source: &SourceFunction) -> bool {
    // LLVM first regions begin at the declaration; two functions on one line
    // stay distinct by their region column. Demangled names can contain
    // generic arguments, so use a whole path symbol token, never a substring.
    let position = (m.line, m.column.saturating_sub(1));
    position >= (source.start.line, source.start.column)
        && position <= (source.signature_end.line, source.signature_end.column)
        && symbol_matches(&m.symbol, &source.name)
}

/// Evaluate only conditions whose values the configured compiler/feature
/// inventory supplies. Build-script cfgs, cfg_attr, target-feature flags and
/// the mixture of test/non-test builds remain explicitly unknown.
fn configured_condition(condition: &str, scope: &Scope, features: &[String]) -> Option<bool> {
    let inner = condition.strip_prefix("cfg(")?.strip_suffix(')')?;
    evaluate(&syn::parse_str::<Meta>(inner).ok()?, scope, features)
}

fn evaluate(meta: &Meta, scope: &Scope, features: &[String]) -> Option<bool> {
    match meta {
        Meta::Path(path) => {
            let name = path.get_ident()?.to_string();
            if matches!(name.as_str(), "unix" | "windows") {
                Some(scope.cfg.contains(&name))
            } else {
                None
            }
        }
        Meta::NameValue(pair) => {
            let key = pair.path.get_ident()?.to_string();
            let syn::Expr::Lit(expr) = &pair.value else {
                return None;
            };
            let syn::Lit::Str(value) = &expr.lit else {
                return None;
            };
            let value = value.value();
            if key == "feature" {
                Some(features.contains(&value))
            } else if matches!(
                key.as_str(),
                "target_os"
                    | "target_arch"
                    | "target_family"
                    | "target_env"
                    | "target_vendor"
                    | "target_pointer_width"
                    | "target_endian"
            ) {
                Some(scope.cfg.contains(&format!("{key}=\"{value}\"")))
            } else {
                None
            }
        }
        Meta::List(list) => {
            let terms = list
                .parse_args_with(
                    syn::punctuated::Punctuated::<Meta, syn::Token![,]>::parse_terminated,
                )
                .ok()?;
            let mut values = terms.iter().map(|m| evaluate(m, scope, features));
            if list.path.is_ident("not") && terms.len() == 1 {
                return values.next()?.map(|v| !v);
            }
            let values = values.collect::<Vec<_>>();
            if list.path.is_ident("all") {
                if values.contains(&Some(false)) {
                    Some(false)
                } else if values.iter().all(Option::is_some) {
                    Some(true)
                } else {
                    None
                }
            } else if list.path.is_ident("any") {
                if values.contains(&Some(true)) {
                    Some(true)
                } else if values.iter().all(Option::is_some) {
                    Some(false)
                } else {
                    None
                }
            } else {
                None
            }
        }
    }
}

fn classify(
    source: &SourceFunction,
    measurements: &[&Measurement],
    scope: &Scope,
    features: &[String],
) -> State {
    if source.exempt {
        return if source.exemption_documented {
            State::ExplicitExemption
        } else {
            State::UndocumentedExemption
        };
    }
    let mut matched = false;
    for m in measurements
        .iter()
        .filter(|m| contains_declaration(m, source))
    {
        matched = true;
        if m.executions > 0 {
            return State::Executed;
        }
    }
    if !matched
        && source
            .conditions
            .iter()
            .any(|c| configured_condition(c, scope, features) == Some(false))
    {
        return State::OutsideConfiguredScope;
    }
    match (matched, source.conditions.is_empty()) {
        (true, _) => State::Zero,
        (false, true) => State::Uninstrumented,
        (false, false) => State::ConditionalUninstrumented,
    }
}

fn inventory_source(
    file: &str,
    text: &str,
    added: &[(u64, u64)],
    measurements: &[&Measurement],
    scope: &Scope,
    features: &[String],
) -> Result<Vec<Finding>> {
    let parsed =
        syn::parse_file(text).with_context(|| format!("parse changed Rust source {file}"))?;
    let mut visitor = Functions::default();
    visitor.in_attrs(&parsed.attrs, |this| this.visit_file(&parsed));
    Ok(visitor
        .items
        .into_iter()
        .filter(|f| {
            added
                .iter()
                .any(|&(a, b)| (a..=b).contains(&(f.start.line as u64)))
        })
        .map(|f| Finding {
            file: file.to_string(),
            line: f.start.line,
            name: f.name.clone(),
            conditions: f.conditions.clone(),
            state: classify(&f, measurements, scope, features),
        })
        .collect())
}

#[derive(Default)]
pub(super) struct Inspection {
    pub(super) findings: Vec<Finding>,
    pub(super) exemptions: Vec<String>,
}

pub(super) fn inspect(
    root: &Path,
    added: &AddedLines,
    inventory: &Inventory,
) -> Result<Inspection> {
    let mut by_file: BTreeMap<&str, Vec<&Measurement>> = BTreeMap::new();
    for m in &inventory.measurements {
        by_file.entry(&m.file).or_default().push(m);
    }
    let mut inspection = Inspection::default();
    for (file, ranges) in added {
        if !file.ends_with(".rs") {
            continue;
        }
        ensure!(
            Path::new(file)
                .components()
                .all(|part| matches!(part, std::path::Component::Normal(_))),
            "invalid diff path {file}"
        );
        let text = fs::read_to_string(root.join(file))
            .with_context(|| format!("read changed Rust source {file}"))?;
        let lines = exemption_lines(&text, ranges)
            .with_context(|| format!("review coverage attributes in {file}"))?;
        inspection
            .exemptions
            .extend(lines.into_iter().map(|line| format!("{file}:{line}")));
        if !file.starts_with("crates/") {
            continue;
        }
        // The actual workspace package manifest, rather than any arbitrary
        // nested fixture/project, defines the qualification scope.
        let Some((_, features)) = inventory
            .scope
            .packages
            .iter()
            .filter(|(p, _)| file.starts_with(&format!("{p}/")))
            .max_by_key(|(p, _)| p.len())
        else {
            continue;
        };
        inspection.findings.extend(inventory_source(
            file,
            &text,
            ranges,
            by_file.get(file.as_str()).map_or(&[], Vec::as_slice),
            &inventory.scope,
            features,
        )?);
    }
    Ok(inspection)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scope() -> Scope {
        Scope {
            feature_args: vec![],
            host: "x86_64-unknown-linux-gnu".into(),
            source_commit: None,
            full_workspace: true,
            runbook_sha256: String::new(),
            cfg: vec!["unix".into(), "target_os=\"linux\"".into()],
            packages: BTreeMap::from([("crates/demo".into(), vec![])]),
            full_sha256: String::new(),
            summary_sha256: String::new(),
        }
    }

    #[test]
    fn source_inventory_distinguishes_zero_absent_and_conditionally_outside() {
        let text = "fn tested() -> i32 { 42 }\nfn never_called() -> i32 { 7 }\n#[cfg(feature = \"other\")]\nfn absent_from_instrumentation() -> i32 { 99 }\nfn missing() {}";
        let root = Path::new("/repo");
        let full = serde_json::json!({"data":[{"functions":[
            {"name":"demo::tested", "count":1, "filenames":["/repo/crates/demo/src/lib.rs"], "regions":[[1,1,1,19,1,0,0,0]]},
            {"name":"demo::never_called", "count":0, "filenames":["/repo/crates/demo/src/lib.rs"], "regions":[[2,1,2,25,0,0,0,0]]}
        ]}]});
        let measurements = project_llvm(root, &full).unwrap();
        let refs = measurements.iter().collect::<Vec<_>>();
        let findings = inventory_source(
            "crates/demo/src/lib.rs",
            text,
            &[(1, 5)],
            &refs,
            &scope(),
            &[],
        )
        .unwrap();
        assert_eq!(
            findings.iter().map(|f| &f.state).collect::<Vec<_>>(),
            [
                &State::Executed,
                &State::Zero,
                &State::OutsideConfiguredScope,
                &State::Uninstrumented,
            ]
        );
        let enabled = vec!["other".to_string()];
        let findings = inventory_source(
            "crates/demo/src/lib.rs",
            text,
            &[(4, 4)],
            &refs,
            &scope(),
            &enabled,
        )
        .unwrap();
        assert_eq!(findings[0].state, State::ConditionalUninstrumented);
    }

    #[test]
    fn multiline_exemptions_require_a_documented_boundary_and_cfg_inheritance() {
        let text = r#"
#[cfg(target_os = "windows")]
mod target {
    /// Coverage exemption: platform IO; test job windows-smoke.
    #[cfg_attr(
        coverage_nightly,
        coverage(off)
    )]
    fn exempt() {}
    #[cfg_attr(coverage_nightly, coverage(off))]
    fn undocumented() {}
    fn absent() {}
}"#;
        let findings = inventory_source(
            "crates/demo/src/lib.rs",
            text,
            &[(1, 20)],
            &[],
            &scope(),
            &[],
        )
        .unwrap();
        assert_eq!(
            findings.iter().map(|f| &f.state).collect::<Vec<_>>(),
            [
                &State::ExplicitExemption,
                &State::UndocumentedExemption,
                &State::OutsideConfiguredScope,
            ]
        );
        assert!(findings[0].conditions[0].contains("windows"));
    }
}
