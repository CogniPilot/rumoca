use super::{
    DaePhaseResult, Document, FailedPhase, FailureAnchor, ModelFailureDiagnostic, PhaseResult,
};
use indexmap::{IndexMap, IndexSet};
use rumoca_core::{Diagnostic as CommonDiagnostic, Label, PhaseError, PrimaryLabel, SourceMap};
use rumoca_core::{SourceId, Span};
use rumoca_ir_ast as ast;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::{Mutex, OnceLock};

pub(super) fn phase_result_to_failures(
    tree: &ast::ClassTree,
    model_name: &str,
    result: &PhaseResult,
) -> Vec<ModelFailureDiagnostic> {
    match result {
        PhaseResult::Success(_) => Vec::new(),
        PhaseResult::NeedsInner {
            missing_inners,
            missing_spans,
        } => vec![ModelFailureDiagnostic {
            model_name: model_name.to_string(),
            phase: Some(FailedPhase::Instantiate),
            error_code: None,
            error: format!(
                "model needs inner declarations: {}",
                missing_inners.join(", ")
            ),
            anchor: FailureAnchor::from_label(missing_inner_primary_label(
                tree,
                model_name,
                missing_spans,
            )),
            secondary_labels: missing_inner_secondary_labels(missing_spans),
            notes: Vec::new(),
        }],
        PhaseResult::Failed {
            phase,
            error,
            error_code,
            diagnostics,
        } => failed_phase_failures(tree, model_name, *phase, error, error_code, diagnostics),
    }
}

pub(super) fn dae_phase_result_to_failures(
    tree: &ast::ClassTree,
    model_name: &str,
    result: &DaePhaseResult,
) -> Vec<ModelFailureDiagnostic> {
    match result {
        DaePhaseResult::Success(_) => Vec::new(),
        DaePhaseResult::NeedsInner {
            missing_inners,
            missing_spans,
        } => vec![ModelFailureDiagnostic {
            model_name: model_name.to_string(),
            phase: Some(FailedPhase::Instantiate),
            error_code: None,
            error: format!(
                "model needs inner declarations: {}",
                missing_inners.join(", ")
            ),
            anchor: FailureAnchor::from_label(missing_inner_primary_label(
                tree,
                model_name,
                missing_spans,
            )),
            secondary_labels: missing_inner_secondary_labels(missing_spans),
            notes: Vec::new(),
        }],
        DaePhaseResult::Failed {
            phase,
            error,
            error_code,
            diagnostics,
            ..
        } => failed_phase_failures(tree, model_name, *phase, error, error_code, diagnostics),
    }
}

/// Structured outcome of a failed strict-reachable-with-recovery compile.
///
/// The string `summary` is what the `Result<_, String>` API returns; the
/// remaining fields carry the machine-readable facts that the string throws
/// away — which phase actually failed, the SPEC_0008 error code (normalized to
/// its bare form, e.g. `ED001` rather than `rumoca::todae::ED001`), and the
/// balance breakdown when the failure is an unbalanced model.
///
/// `phase: None` means the compile never reached a model phase at all: parse or
/// resolve failed first. Callers must not attribute those failures to ToDae.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct StrictCompileFailure {
    pub summary: String,
    pub phase: Option<FailedPhase>,
    pub error_code: Option<String>,
    pub balance_detail: Option<Box<rumoca_phase_dae::balance::BalanceDetail>>,
    pub failures: Vec<ModelFailureDiagnostic>,
    /// The source map the failures' labels point into, so a renderer can show
    /// their locations.
    pub source_map: Box<SourceMap>,
}

impl StrictCompileFailure {
    /// Failure that never reached a model phase (parse/resolve stage).
    pub(super) fn pre_phase(
        summary: String,
        failures: Vec<ModelFailureDiagnostic>,
        source_map: Box<SourceMap>,
    ) -> Self {
        let error_code = first_error_code(&failures);
        Self {
            summary,
            phase: None,
            error_code,
            balance_detail: None,
            failures,
            source_map,
        }
    }

    /// Failure attributed to the requested model's DAE phase result.
    pub(super) fn from_dae_phase_result(
        summary: String,
        result: &DaePhaseResult,
        failures: Vec<ModelFailureDiagnostic>,
        source_map: Box<SourceMap>,
    ) -> Self {
        match result {
            DaePhaseResult::Failed {
                phase,
                error_code,
                balance_detail,
                ..
            } => Self {
                summary,
                phase: Some(*phase),
                error_code: error_code.as_deref().map(short_error_code),
                balance_detail: balance_detail.clone(),
                failures,
                source_map,
            },
            // A missing `inner` is diagnosed by instantiation, so the model did
            // reach a model phase. Reporting `phase: None` here would render as
            // `Resolve` and mislabel the failure.
            DaePhaseResult::NeedsInner { .. } => Self {
                summary,
                phase: Some(FailedPhase::Instantiate),
                error_code: first_error_code(&failures),
                balance_detail: None,
                failures,
                source_map,
            },
            DaePhaseResult::Success(_) => Self::pre_phase(summary, failures, source_map),
        }
    }

    /// The phase name used by MSL/worker artifacts. Falls back to `Resolve`
    /// because a `None` phase means the compile failed before instantiation.
    pub fn phase_name(&self) -> &'static str {
        match self.phase {
            Some(FailedPhase::Instantiate) => "Instantiate",
            Some(FailedPhase::Typecheck) => "Typecheck",
            Some(FailedPhase::Flatten) => "Flatten",
            Some(FailedPhase::ToDae) => "ToDae",
            None => "Resolve",
        }
    }
}

fn short_error_code(code: &str) -> String {
    rumoca_core::short_phase_error_code(code).to_string()
}

fn first_error_code(failures: &[ModelFailureDiagnostic]) -> Option<String> {
    failures
        .iter()
        .find_map(|failure| failure.error_code.as_deref())
        .map(short_error_code)
}

/// One failure per spanned phase diagnostic when the phase produced them, so
/// the CLI renders each error at its real source location; otherwise a single
/// failure anchored at the model class header.
fn failed_phase_failures(
    tree: &ast::ClassTree,
    model_name: &str,
    phase: FailedPhase,
    error: &str,
    error_code: &Option<String>,
    diagnostics: &[CommonDiagnostic],
) -> Vec<ModelFailureDiagnostic> {
    let spanned: Vec<ModelFailureDiagnostic> = diagnostics
        .iter()
        .filter(|diag| diag.is_error())
        .filter_map(|diag| {
            let (primary_label, secondary_labels) = ModelFailureDiagnostic::split_labels(diag)?;
            Some(ModelFailureDiagnostic {
                model_name: model_name.to_string(),
                phase: Some(phase),
                error_code: diag.code.clone(),
                error: diag.message.clone(),
                anchor: FailureAnchor::At(primary_label),
                secondary_labels,
                notes: diag.notes.clone(),
            })
        })
        .collect();
    if !spanned.is_empty() {
        return spanned;
    }
    // An error without a source label is anchored at the model; it keeps the
    // error's notes.
    vec![ModelFailureDiagnostic {
        model_name: model_name.to_string(),
        phase: Some(phase),
        error_code: error_code.clone(),
        error: error.to_string(),
        anchor: FailureAnchor::from_label(class_primary_label(tree, model_name, "phase failed")),
        secondary_labels: Vec::new(),
        notes: diagnostics
            .iter()
            .filter(|diag| diag.is_error())
            .flat_map(|diag| diag.notes.iter().cloned())
            .collect(),
    }]
}

pub(super) fn class_primary_span(tree: &ast::ClassTree, model_name: &str) -> Option<Span> {
    let class = tree.get_class_by_qualified_name(model_name)?;
    Some(class_name_span(tree, class))
}

/// The span of `class`'s name in `tree`.
pub(super) fn class_name_span(tree: &ast::ClassTree, class: &ast::ClassDef) -> Span {
    let name_location = &class.name.location;
    let start = name_location.start as usize;
    let end = (name_location.end as usize).max(start.saturating_add(1));
    tree.source_map
        .try_span(name_location.source, start, end)
        .unwrap_or_else(|| default_tree_span(&tree.source_map))
}

pub(super) fn collect_parse_failures_for_files(
    documents: &IndexMap<String, Arc<Document>>,
    source_map: &SourceMap,
    files: &IndexSet<String>,
) -> Vec<ModelFailureDiagnostic> {
    if files.is_empty() {
        return Vec::new();
    }
    // `same_path` against each target file, with the files' keys taken once
    // rather than once per document.
    let file_keys: std::collections::HashSet<PathBuf> = files
        .iter()
        .map(|file| canonicalized_path_key(file))
        .collect();
    documents
        .values()
        .flat_map(|doc| {
            let is_target_file =
                files.contains(&doc.uri) || file_keys.contains(&canonicalized_path_key(&doc.uri));
            if !is_target_file {
                return Vec::new();
            }
            collect_document_parse_failures(doc, source_map)
        })
        .collect()
}

pub(super) fn collect_parse_error_diagnostics(
    documents: &IndexMap<String, Arc<Document>>,
    source_map: &SourceMap,
) -> Vec<CommonDiagnostic> {
    let mut out = Vec::new();
    for doc in documents.values() {
        out.extend(document_parse_diagnostics(doc, source_map));
    }
    out
}

pub(super) fn document_parse_diagnostics(
    doc: &Document,
    source_map: &SourceMap,
) -> Vec<CommonDiagnostic> {
    if !doc.parse_errors().is_empty() {
        return doc
            .parse_errors()
            .iter()
            .map(|error| parse_error_to_common_diagnostic(error, doc, source_map))
            .collect();
    }

    let Some(err) = doc.parse_error() else {
        return Vec::new();
    };
    if let Some(span) = doc_default_parse_span(doc, source_map) {
        return vec![
            CommonDiagnostic::error(
                "syntax-error",
                err.to_string(),
                PrimaryLabel::new(span).with_message("parse error in this document"),
            )
            .with_note(format!("document: {}", doc.uri)),
        ];
    }
    vec![
        CommonDiagnostic::global_error(
            "EI000",
            format!(
                "internal error: missing source-map entry for parse diagnostics document '{}'",
                doc.uri
            ),
        )
        .with_note(format!("original parse error: {err}")),
    ]
}

pub(super) fn default_tree_span(source_map: &SourceMap) -> Span {
    let Some(source_id) = source_map.first_source_id() else {
        return Span::from_offsets(SourceId::DUMMY, 0, 1);
    };
    if let Some((_, content)) = source_map.get_source(source_id) {
        return leading_non_whitespace_span(source_id, content);
    }
    Span::from_offsets(source_id, 0, 1)
}

pub(super) fn collect_target_source_files(
    tree: &ast::ClassTree,
    targets: &[String],
) -> IndexSet<String> {
    collect_target_class_sources(tree, targets, |_| {})
}

/// Visit the declarations and source files selected by the same exact
/// lexical ancestry.
pub(super) fn collect_target_class_sources(
    tree: &ast::ClassTree,
    targets: &[String],
    mut visit_name: impl FnMut(&str),
) -> IndexSet<String> {
    let class_index = ast::ClassDefIndex::from_tree(tree);
    let mut files = IndexSet::new();
    let mut visited = std::collections::HashSet::new();
    for target in targets {
        let Some(def_id) = class_index.def_id_by_qualified_name(target) else {
            continue;
        };
        for ancestor in class_index.def_ancestry(def_id) {
            if !visited.insert(ancestor) {
                continue;
            }
            if let Some(name) = class_index.qualified_name(ancestor) {
                visit_name(name);
            }
            if let Some(class) = class_index.get(ancestor) {
                files.extend(source_file_key(&tree.source_map, class.location.source));
            }
        }
    }
    files
}

/// The per-file key a target and a diagnostic are matched on.
///
/// A source the map has no name for must not be dropped from the target set:
/// silently losing it would suppress every resolve failure raised in that file
/// (SPEC_0008 fail-fast). Its stable placeholder name is used instead, which
/// both sides of the match agree on because they derive it the same way.
///
/// `SourceId::DUMMY` is the one case with no file to key on at all: it marks
/// compiler-generated constructs, and inventing a key for it would attach
/// unrelated source-free diagnostics to every target.
fn source_file_key(source_map: &SourceMap, source: SourceId) -> Option<String> {
    if source == SourceId::DUMMY {
        return None;
    }
    Some(
        source_map
            .name(source)
            .map(str::to_string)
            .unwrap_or_else(|| rumoca_core::placeholder_source_name(source)),
    )
}

fn class_primary_label(tree: &ast::ClassTree, model_name: &str, message: &str) -> Option<Label> {
    let span = class_primary_span(tree, model_name)?;
    Some(Label::primary(span).with_message(message))
}

fn missing_inner_primary_label(
    tree: &ast::ClassTree,
    model_name: &str,
    missing_spans: &[Span],
) -> Option<Label> {
    missing_spans
        .first()
        .copied()
        .map(|span| Label::primary(span).with_message("missing matching `inner`"))
        .or_else(|| class_primary_label(tree, model_name, "model needs inner declarations"))
}

/// The remaining `outer` declarations that also lack an `inner`.
///
/// The first span anchors the report; naming only that one would report a
/// single site for a failure that has several, so the rest are carried as
/// secondary labels rather than discarded.
fn missing_inner_secondary_labels(missing_spans: &[Span]) -> Vec<Label> {
    missing_spans
        .iter()
        .skip(1)
        .map(|span| Label::secondary(*span).with_message("missing matching `inner`"))
        .collect()
}

fn collect_document_parse_failures(
    doc: &Document,
    source_map: &SourceMap,
) -> Vec<ModelFailureDiagnostic> {
    if !doc.parse_errors().is_empty() {
        return doc
            .parse_errors()
            .iter()
            .map(|error| {
                let diagnostic = parse_error_to_common_diagnostic(error, doc, source_map);
                let (primary_label, secondary_labels) =
                    ModelFailureDiagnostic::split_labels(&diagnostic).unzip();
                ModelFailureDiagnostic {
                    model_name: doc.uri.clone(),
                    phase: None,
                    error_code: diagnostic.code.clone(),
                    error: diagnostic.message,
                    anchor: FailureAnchor::from_label(primary_label),
                    secondary_labels: secondary_labels.unwrap_or_default(),
                    notes: diagnostic.notes,
                }
            })
            .collect();
    }

    let Some(err) = doc.parse_error() else {
        return Vec::new();
    };
    vec![ModelFailureDiagnostic {
        model_name: doc.uri.clone(),
        phase: None,
        error_code: Some("syntax-error".to_string()),
        error: err.to_string(),
        anchor: FailureAnchor::from_label(
            doc_default_parse_span(doc, source_map)
                .map(|span| Label::primary(span).with_message("parse error in this document")),
        ),
        secondary_labels: Vec::new(),
        notes: Vec::new(),
    }]
}

fn parse_error_to_common_diagnostic(
    error: &crate::parse::ParseError,
    doc: &Document,
    source_map: &SourceMap,
) -> CommonDiagnostic {
    let span = error.span();
    if source_map.name(span.source).is_none() {
        return CommonDiagnostic::global_error(
            "EI000",
            format!(
                "internal error: parser diagnostic for '{}' references missing source {:?}",
                doc.uri, span.source
            ),
        )
        .with_note(format!("document: {}", doc.uri));
    }
    error
        .to_diagnostic()
        .with_note(format!("document: {}", doc.uri))
}

fn doc_default_parse_span(doc: &Document, source_map: &SourceMap) -> Option<Span> {
    Some(leading_non_whitespace_span(
        document_source_id(doc, source_map)?,
        &doc.content,
    ))
}

fn document_source_id(doc: &Document, source_map: &SourceMap) -> Option<SourceId> {
    source_map.get_id(&doc.uri)
}

fn leading_non_whitespace_span(source_id: SourceId, content: &str) -> Span {
    if content.is_empty() {
        return Span::from_offsets(source_id, 0, 1);
    }
    if let Some((start, ch)) = content.char_indices().find(|(_, ch)| !ch.is_whitespace()) {
        return Span::from_offsets(source_id, start, start + ch.len_utf8());
    }
    let end = content.chars().next().map_or(1, |ch| ch.len_utf8());
    Span::from_offsets(source_id, 0, end)
}

pub(super) fn same_path(left: &str, right: &str) -> bool {
    if left == right {
        return true;
    }
    let left_key = canonicalized_path_key(left);
    let right_key = canonicalized_path_key(right);
    left_key == right_key
}

fn canonicalized_path_key(path: &str) -> PathBuf {
    static CANON_CACHE: OnceLock<Mutex<HashMap<String, PathBuf>>> = OnceLock::new();
    let cache = CANON_CACHE.get_or_init(|| Mutex::new(HashMap::new()));

    if let Ok(guard) = cache.lock()
        && let Some(cached) = guard.get(path)
    {
        return cached.clone();
    }

    let resolved = std::fs::canonicalize(path).unwrap_or_else(|_| PathBuf::from(path));

    if let Ok(mut guard) = cache.lock() {
        guard.insert(path.to_string(), resolved.clone());
    }

    resolved
}

/// SPEC_0008: the requested class cannot be the compiled model.
const ER100_ROOT_NOT_COMPILABLE: &str = "ER100";

/// The failure for a requested class that cannot be the compiled model: its
/// kind is refused (labelled at its name), or no class of that name exists.
pub(super) fn root_refusal_failure(
    model_name: &str,
    refusal: &super::RootRefusal,
) -> ModelFailureDiagnostic {
    let at =
        |span: Span, message: String| FailureAnchor::At(Label::primary(span).with_message(message));
    let (error, anchor) = match refusal {
        super::RootRefusal::Kind { kind, declared_at } => (
            format!(
                "{model_name} is a {}, which cannot be compiled as the model; \
                 only a model, block, class or record can",
                kind.as_str()
            ),
            at(*declared_at, format!("{} declared here", kind.as_str())),
        ),
        super::RootRefusal::MissingFrom {
            package,
            class,
            package_at,
        } => (
            format!(
                "{package} has no class {class}, so {model_name} cannot be compiled as the model"
            ),
            at(*package_at, format!("no class {class} here")),
        ),
        // The one place a failure is stated to have no place in the source.
        super::RootRefusal::NotFound => (
            format!("{model_name} is not defined, so it cannot be compiled as the model"),
            FailureAnchor::NotInSource,
        ),
    };
    ModelFailureDiagnostic {
        model_name: model_name.to_string(),
        phase: None,
        error_code: Some(ER100_ROOT_NOT_COMPILABLE.to_string()),
        error,
        anchor,
        secondary_labels: Vec::new(),
        notes: Vec::new(),
    }
}

/// Admit `model_name` as the compiled model, or fail with the typed refusal.
/// Every compile entry point admits its root here, by the verdict
/// `requested_root` gave on a tree that holds every class (it is the one rule);
/// diagnostics-only resolution does not, so an editor may still check a package
/// or a function.
pub(super) fn admit_root(
    verdict: &Result<String, super::RootRefusal>,
    model_name: &str,
    source_map: &SourceMap,
) -> Result<(), super::StrictTargetResolutionFailure> {
    match verdict {
        Ok(_) => Ok(()),
        Err(refusal) => Err(super::StrictTargetResolutionFailure {
            failures: vec![root_refusal_failure(model_name, refusal)],
            diagnostics: Vec::new(),
            source_map: Box::new(source_map.clone()),
        }),
    }
}

/// A refused root together with every document that failed to parse and could
/// have declared it: a class that a failed parse dropped is missing for that
/// reason, so those parse failures come first and the refusal follows. A
/// document declares classes under its `within` prefix or its own top-level
/// classes, so one whose prefix and classes begin with another name cannot
/// hold the root, and its parse error does not lead the refusal.
pub(super) fn with_parse_causes(
    mut failure: super::StrictTargetResolutionFailure,
    documents: &IndexMap<String, Arc<Document>>,
    model_name: &str,
) -> super::StrictTargetResolutionFailure {
    let source_map = failure.source_map.as_ref();
    let root =
        rumoca_core::split_first_top_level(model_name).map_or(model_name, |(first, _)| first);
    let causes: IndexMap<String, Arc<Document>> = documents
        .iter()
        .filter(|(_, doc)| could_declare(doc, root))
        .map(|(uri, doc)| (uri.clone(), Arc::clone(doc)))
        .collect();
    let mut failures: Vec<ModelFailureDiagnostic> = causes
        .values()
        .flat_map(|doc| collect_document_parse_failures(doc, source_map))
        .collect();
    if failures.is_empty() {
        return failure;
    }
    failure
        .diagnostics
        .extend(collect_parse_error_diagnostics(&causes, source_map));
    failures.append(&mut failure.failures);
    failure.failures = failures;
    failure
}

/// Whether `doc` could declare a class whose first name is `root`: its
/// `within` prefix begins with it, or one of its top-level classes is it. A
/// document whose parse recovered nothing is kept, since what it declares is
/// not known.
fn could_declare(doc: &Document, root: &str) -> bool {
    let definition = doc.best_effort();
    if let Some(within) = &definition.within
        && let Some(first) = within.name.first()
    {
        return first.text.as_ref() == root;
    }
    definition.classes.is_empty() || definition.classes.contains_key(root)
}

/// Why the requested model has no result: its first failure. Every path that
/// ends without a result records why (a refused or missing root is refused at
/// admission, `admit_root`), so no cause is ever guessed.
pub(super) fn requested_missing_result_message(
    requested_model: &str,
    failures: &[ModelFailureDiagnostic],
) -> String {
    debug_assert!(
        !failures.is_empty(),
        "a compile that ends without a result records why"
    );
    match failures.first() {
        Some(failure) => format!("{requested_model} could not be compiled: {}", failure.error),
        None => format!(
            "{requested_model} could not be compiled, and no diagnostic was recorded (internal error)"
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn needs_inner_failure_is_attributed_to_instantiation() {
        let result = DaePhaseResult::NeedsInner {
            missing_inners: vec!["world".to_string()],
            missing_spans: Vec::new(),
        };
        let failure = StrictCompileFailure::from_dae_phase_result(
            "model needs inner declarations: world".to_string(),
            &result,
            Vec::new(),
            Box::new(SourceMap::new()),
        );
        assert_eq!(failure.phase, Some(FailedPhase::Instantiate));
        assert_eq!(failure.phase_name(), "Instantiate");
    }

    /// A document's parse failures are reported when a target file names it,
    /// spelled exactly or by another path to the same file, and not otherwise.
    #[test]
    fn parse_failures_follow_the_target_files_by_path() {
        let dir = tempfile::tempdir().expect("temporary directory");
        let broken = "model M Real x end M;";
        let mut documents = IndexMap::new();
        for name in ["a.mo", "b.mo", "c.mo"] {
            let path = dir.path().join(name);
            std::fs::write(&path, broken).expect("write source");
            let uri = path.to_string_lossy().into_owned();
            let syntax = crate::parse::parse_source_to_syntax(broken, &uri);
            documents.insert(
                uri.clone(),
                Arc::new(Document::new(uri, broken.to_string(), syntax)),
            );
        }
        let uri = |name: &str| dir.path().join(name).to_string_lossy().into_owned();
        let other_spelling = dir.path().join(".").join("b.mo");
        let files: IndexSet<String> = [uri("a.mo"), other_spelling.to_string_lossy().into_owned()]
            .into_iter()
            .collect();

        let failures = collect_parse_failures_for_files(&documents, &SourceMap::new(), &files);

        let mut reported: Vec<_> = failures
            .iter()
            .map(|failure| failure.model_name.clone())
            .collect();
        reported.dedup();
        assert_eq!(reported, [uri("a.mo"), uri("b.mo")]);
    }
}
