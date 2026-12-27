//! SPEC_0021 file-size gate and production span-debt accounting.

use super::super::*;
use super::helpers::*;

/// SPEC_0021's action threshold: a Rust file over it is listed in the
/// file-size ceilings and may only shrink.
const SPEC_0021_ACTION_LINES: usize = 2000;

/// The ceilings file: one `lines<TAB>path` row per Rust file over the
/// threshold, its line count when it was listed; `#` lines are comments.
fn file_size_ceilings(text: &str) -> std::collections::BTreeMap<String, usize> {
    text.lines()
        .filter(|line| !line.trim().is_empty() && !line.starts_with('#'))
        .map(|line| {
            let (lines, path) = line
                .split_once('\t')
                .unwrap_or_else(|| panic!("a ceilings row is lines<TAB>path: {line:?}"));
            let lines = lines
                .parse()
                .unwrap_or_else(|_| panic!("a ceiling is a line count: {line:?}"));
            (path.to_string(), lines)
        })
        .collect()
}

/// What breaks the ceilings, for `files` (each workspace-relative path with its
/// line count): a file over the threshold that is not listed, a listed file over
/// its ceiling, a listed file under its ceiling (the ceiling must come down to it,
/// so a shrink is recorded and can't be grown back silently), and a listed file
/// at or under the threshold or gone (its row must be removed). Each is named with its path and counts.
fn file_size_findings(
    files: &[(String, usize)],
    ceilings: &std::collections::BTreeMap<String, usize>,
) -> Vec<String> {
    let mut findings = Vec::new();
    for (path, lines) in files {
        match ceilings.get(path) {
            None if *lines > SPEC_0021_ACTION_LINES => findings.push(format!(
                "{path}: {lines} lines is over {SPEC_0021_ACTION_LINES} and not in the ceilings"
            )),
            Some(ceiling) if lines > ceiling => findings.push(format!(
                "{path}: {lines} lines is over its ceiling of {ceiling}; it may only shrink"
            )),
            Some(_) if *lines <= SPEC_0021_ACTION_LINES => findings.push(format!(
                "{path}: {lines} lines is at or under {SPEC_0021_ACTION_LINES}; remove its ceiling"
            )),
            Some(ceiling) if lines < ceiling => findings.push(format!(
                "{path}: shrank to {lines} lines; lower its ceiling from {ceiling} to {lines}"
            )),
            _ => {}
        }
    }
    for path in ceilings.keys() {
        if !files.iter().any(|(file, _)| file == path) {
            findings.push(format!(
                "{path}: has a ceiling but no longer exists; remove it"
            ));
        }
    }
    findings
}

#[test]
fn test_rs_files_stay_under_spec_0021_hard_limit() {
    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);
    let files: Vec<(String, usize)> = rs_files
        .into_iter()
        .filter(|path| is_line_count_checked_source_file(path))
        .filter_map(|path| {
            let lines = fs::read_to_string(&path).ok()?.lines().count();
            let rel = path
                .strip_prefix(&root)
                .ok()?
                .to_string_lossy()
                .replace('\\', "/");
            Some((rel, lines))
        })
        .collect();
    let ceilings = file_size_ceilings(
        &fs::read_to_string(root.join("crates/rumoca/tests/fixtures/file_size_ceilings.tsv"))
            .expect("read the SPEC_0021 file-size ceilings"),
    );
    let findings = file_size_findings(&files, &ceilings);
    assert!(
        findings.is_empty(),
        "SPEC_0021 file-size ceilings (crates/rumoca/tests/fixtures/file_size_ceilings.tsv): \
{findings:#?}"
    );
}

/// The source gates walk `crates/` on disk, so nothing may be built inside it.
/// Four crates there are their own workspace, and Cargo would give each a
/// `target` folder of its own beside its manifest; the repository's Cargo
/// configuration sends every build to the one folder at the root instead.
#[test]
fn every_cargo_run_builds_into_the_one_target_folder_at_the_root() {
    let root = workspace_root();
    let config =
        fs::read_to_string(root.join(".cargo/config.toml")).expect("read .cargo/config.toml");
    let config = toml::from_str::<toml::Table>(&config).expect("parse .cargo/config.toml");
    assert_eq!(
        config
            .get("build")
            .and_then(|build| build.get("target-dir"))
            .and_then(toml::Value::as_str),
        Some("target"),
        "a crate that is its own workspace builds into crates/<name>/target without this, \
         where the SPEC_0021 file-size gate counts generated files"
    );
}

#[test]
fn file_size_ceilings_refuse_growth_unlisted_files_and_stale_rows() {
    let ceilings = file_size_ceilings(
        "# comment\n3000\tcrates/a.rs\n2500\tcrates/b.rs\n2400\tcrates/gone.rs\n2600\tcrates/d.rs\n",
    );
    let files = [
        ("crates/a.rs".to_string(), 3001),     // grew past its ceiling
        ("crates/b.rs".to_string(), 1990),     // shrank under the threshold: stale row
        ("crates/c.rs".to_string(), 2001),     // over the threshold, unlisted
        ("crates/small.rs".to_string(), 1999), // under the threshold, unlisted: fine
        ("crates/d.rs".to_string(), 2550),     // shrank, still over: lower the ceiling
    ];
    let findings = file_size_findings(&files, &ceilings);
    assert_eq!(findings.len(), 5, "{findings:#?}");
    assert!(findings[0].contains("crates/a.rs") && findings[0].contains("may only shrink"));
    assert!(findings[1].contains("crates/b.rs") && findings[1].contains("remove its ceiling"));
    assert!(findings[2].contains("crates/c.rs") && findings[2].contains("not in the ceilings"));
    assert!(
        findings[3].contains("crates/d.rs")
            && findings[3].contains("lower its ceiling from 2600 to 2550"),
        "{}",
        findings[3]
    );
    assert!(findings[4].contains("crates/gone.rs") && findings[4].contains("no longer exists"));
    // A listed file passes only exactly at its ceiling.
    let holding = [
        ("crates/a.rs".to_string(), 3000),
        ("crates/b.rs".to_string(), 2500),
        ("crates/d.rs".to_string(), 2600),
    ];
    let mut both = ceilings.clone();
    both.remove("crates/gone.rs");
    assert!(file_size_findings(&holding, &both).is_empty());
}

#[test]
fn test_production_dummy_span_fallbacks_do_not_increase() {
    const MAX_DUMMY_SPAN_FALLBACKS: usize = 0;

    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_dummy_span_fallback_counted_file(path))
        .flat_map(|path| dummy_span_fallback_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production Span::DUMMY fallback expressions increased from the \
baseline of {MAX_DUMMY_SPAN_FALLBACKS} to {}. SPEC_0008 requires preserving \
real provenance or bubbling an explicit unspanned error instead of falling \
back to Span::DUMMY. New code must remove at least as many fallback sites as \
it adds. Offenders: {offenders:#?}",
        offenders.len()
    );
}

#[test]
fn test_production_expression_span_dummy_fallbacks_do_not_increase() {
    const MAX_EXPRESSION_SPAN_DUMMY_FALLBACKS: usize = 0;

    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| expression_span_dummy_fallback_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production expression/reference span fallbacks to Span::DUMMY increased from \
the baseline of {MAX_EXPRESSION_SPAN_DUMMY_FALLBACKS} to {}. Source-derived IR \
must use a required owner span and bubble a typed unspanned contract error when \
provenance is missing; new code must remove at least as many fallback sites as \
it adds. Offenders: {offenders:#?}",
        offenders.len()
    );
}

#[test]
fn test_production_source_map_dummy_span_fallbacks_do_not_increase() {
    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_dummy_span_fallback_counted_file(path))
        .flat_map(|path| source_map_location_to_span_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production SourceMap::location_to_span calls are forbidden because \
that API falls back to Span::DUMMY when source lookup fails. New code must use \
try_location_to_span and bubble missing source context explicitly instead of \
silently manufacturing dummy provenance. Offenders: {offenders:#?}",
    );
}

#[test]
fn test_span_type_does_not_implement_default() {
    let path = workspace_root().join("crates/rumoca-core/src/ir_primitives.rs");
    let content = fs::read_to_string(&path).expect("read rumoca-core ir primitives");
    let span_struct = content
        .find("pub struct Span")
        .expect("Span struct declaration should exist");
    let prefix = &content[..span_struct];
    let derive_start = prefix.rfind("#[derive(");
    let derive_default = derive_start
        .and_then(|start| {
            prefix[start..]
                .find(")]")
                .map(|end| &prefix[start..start + end])
        })
        .is_some_and(|derive| derive.contains("Default"));

    assert!(
        !derive_default && !content.contains("impl Default for Span"),
        "Span must not implement Default; use Span::DUMMY only at explicit \
source-free boundaries or Span::source_free_serde_default for serde absent-span \
compatibility"
    );
}

#[test]
fn test_production_span_defaults_are_forbidden() {
    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| default_span_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production span fields must not be default-constructed because \
Span::default() creates the dummy sentinel and hides provenance loss. Use a real owner \
span, bubble a provenance error, or route explicitly source-free constructs \
through a named helper. Offenders: {offenders:#?}"
    );
}

#[test]
fn test_production_dummy_span_uses_do_not_increase() {
    const MAX_DUMMY_SPAN_USES: usize = 0;

    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| dummy_span_use_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production Span::DUMMY uses increased from the baseline of \
{MAX_DUMMY_SPAN_USES} to {}. SPEC_0008 requires preserving real provenance \
where possible; new source-free IR must use an explicit generated/unspanned \
path instead of adding direct dummy-span construction. Offenders: {offenders:#?}",
        offenders.len()
    );
}

#[test]
fn test_production_source_free_span_escape_hatches_do_not_increase() {
    const MAX_SOURCE_FREE_SPAN_ESCAPE_HATCHES: usize = 0;

    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| source_free_span_escape_hatch_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production source-free span escape-hatch uses increased from the \
baseline of {MAX_SOURCE_FREE_SPAN_ESCAPE_HATCHES} to {}. Source-free spans are \
only valid at explicit serde/default or source-free IR boundaries; source-derived \
lowering must preserve an owner span or bubble an unspanned contract error. \
Offenders: {offenders:#?}",
        offenders.len()
    );
}

#[test]
fn test_generated_subscripts_do_not_use_dummy_span_in_new_production_code() {
    const MAX_GENERATED_SUBSCRIPT_DUMMY_SPANS: usize = 0;

    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| generated_dummy_subscript_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production generated subscripts using Span::DUMMY increased from the \
baseline of {MAX_GENERATED_SUBSCRIPT_DUMMY_SPANS} to {}. Generated subscripts \
must inherit an owner span from the source expression, equation, or declaration \
that caused them. Offenders: {offenders:#?}",
        offenders.len()
    );
}

#[test]
fn test_generated_span_helpers_are_forbidden() {
    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| generated_span_helper_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production generated span helpers are forbidden because generated \
source-derived IR should inherit a real owner span. Truly source-free \
boundaries must be named explicitly as source-free/unspanned instead of \
        `generated_*_span`. Offenders: {offenders:#?}"
    );
}

#[test]
fn test_raw_generated_subscript_constructors_do_not_increase() {
    const MAX_RAW_GENERATED_SUBSCRIPT_CONSTRUCTORS: usize = 0;

    let root = workspace_root();
    let mut rs_files = Vec::new();
    collect_rs_files(&root.join("crates"), &mut rs_files);

    let offenders = rs_files
        .into_iter()
        .filter(|path| is_production_span_debt_counted_file(path))
        .flat_map(|path| raw_generated_subscript_locations(&path))
        .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "production raw generated-subscript constructors increased from the \
baseline of {MAX_RAW_GENERATED_SUBSCRIPT_CONSTRUCTORS} to {}. Fallible \
production code should prefer `try_generated_*` or `generated_*_with_provenance` \
so dummy spans cannot silently enter generated IR. Offenders: {offenders:#?}",
        offenders.len()
    );
}

#[test]
fn test_production_source_lines_skip_inline_cfg_test_modules() {
    let content = r#"
fn production() {
    let _span = Span::DUMMY;
}

#[cfg(test)]
mod tests {
    fn fixture() {
        let _span = Span::DUMMY;
    }
}

fn production_after_tests() {
    let _span = rumoca_core::Span::DUMMY;
}
"#;

    let direct_uses = production_source_lines(content)
        .filter(|(_, line)| line_has_dummy_span_use(line))
        .count();

    assert_eq!(direct_uses, 2);
}

#[test]
fn test_dummy_span_scan_ignores_string_literals() {
    assert!(!line_has_dummy_span_use(
        r#"let needles = ["SourceId(0)", "Span::DUMMY"];"#
    ));
    assert!(!line_has_dummy_span_use(
        r##"let snippet = r#"let span = Span::DUMMY;"#;"##
    ));
    assert!(!line_has_dummy_span_use(
        "let span = real_span; // Span::DUMMY"
    ));
    assert!(line_has_dummy_span_use("let span = Span::DUMMY;"));
}
