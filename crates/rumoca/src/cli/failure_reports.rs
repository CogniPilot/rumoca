//! Miette reports for CLI errors, compile failures and source diagnostics.

use super::*;

/// Build a miette [`Report`] for any CLI error, preferring the compiler's own
/// diagnostic codes when the error is a [`CompilerError`] or a [`CodegenError`].
///
/// The `--emit <stage>-mo` dumps render through the codegen crate directly, so
/// their refusals arrive unwrapped. Reporting both keeps one refusal carrying
/// one stable code whichever emission surface raised it, rather than a code a
/// caller can match on from `--target` but not from `--emit`.
pub fn build_cli_error_report(error: &anyhow::Error) -> Report {
    if let Some(compiler_error) = error.downcast_ref::<CompilerError>() {
        return Report::new(compiler_error.clone());
    }
    if let Some(codegen_error) = error.downcast_ref::<CodegenError>() {
        return Report::new(codegen_error.clone());
    }
    let mut message = error.to_string();
    for cause in error.chain().skip(1) {
        message.push_str("\n\nCaused by:\n  ");
        message.push_str(&cause.to_string());
    }
    Report::msg(message)
}

pub fn build_source_diagnostic_report(
    diagnostic: &CommonDiagnostic,
    source_map: &SourceMap,
) -> Report {
    if !diagnostic.labels.is_empty() {
        return Report::new(diagnostic.to_miette_with_source_map(source_map));
    }

    let severity = match diagnostic.severity {
        DiagnosticSeverity::Error => Severity::Error,
        DiagnosticSeverity::Warning => Severity::Warning,
        DiagnosticSeverity::Note => Severity::Advice,
    };
    let message = diagnostic
        .code
        .as_ref()
        .map(|code| format!("[{code}] {}", diagnostic.message))
        .unwrap_or_else(|| diagnostic.message.clone());
    Report::new(MietteDiagnostic::new(message).with_severity(severity))
}

/// Render a compile failure as the whole diagnostic it came from.
///
/// A phase diagnostic is more than one span: `EF026` names both the subscripted
/// `connect` endpoint and the declaration that has no such dimension, and every
/// phase error's `help(...)` text arrives as a note. Anchoring the report on the
/// primary label and dropping the rest would leave the CLI showing strictly less
/// than the LSP and the API already show for the same error.
///
/// Miette renders one source per report, so labels that live in the anchor's
/// file become miette labels (it draws the snippet and the `file:line:col`
/// headers, all one-based) and labels in any *other* file become notes carrying
/// an explicit one-based `file:line:col` — the alternative, silently dropping
/// them, is what this function exists to stop.
pub fn build_compile_failure_report(
    failure: &rumoca_compile::compile::ModelFailureDiagnostic,
    source_map: &rumoca_core::SourceMap,
) -> Report {
    let label = match &failure.anchor {
        FailureAnchor::At(label) => label,
        // Stated where the failure was raised: nothing in the source stands for it.
        FailureAnchor::NotInSource => {
            return build_compile_failure_unanchored_report(failure, None);
        }
        FailureAnchor::Unlabelled => {
            return build_compile_failure_unanchored_report(
                failure,
                Some("internal compiler diagnostic is missing a primary source label"),
            );
        }
    };
    let Some((file_name, source)) = source_map.get_source(label.span.source) else {
        return build_compile_failure_unanchored_report(
            failure,
            Some("internal compiler diagnostic references a missing source file"),
        );
    };
    let display_name = display_source_name(file_name);
    let message = if let Some(code) = &failure.error_code {
        format!("\x1b[31m[{code}]\x1b[0m {}", failure.error)
    } else {
        failure.error.clone()
    };

    let (start, len) = clamped_label_offsets(label.span, source);
    let mut labels = vec![LabeledSpan::new_primary_with_span(
        Some(label.message.clone().unwrap_or_else(|| "error".to_string())),
        (start, len),
    )];
    let mut notes = Vec::new();
    for secondary in &failure.secondary_labels {
        if secondary.span.source == label.span.source {
            let (start, len) = clamped_label_offsets(secondary.span, source);
            labels.push(LabeledSpan::new_with_span(
                secondary.message.clone(),
                (start, len),
            ));
        } else {
            notes.push(cross_source_label_note(secondary, source_map));
        }
    }
    notes.extend(failure.notes.iter().cloned());

    let mut diagnostic = MietteDiagnostic::new(message)
        .with_severity(Severity::Error)
        .with_labels(labels);
    if !notes.is_empty() {
        diagnostic = diagnostic.with_help(notes.join("\n"));
    }
    Report::new(diagnostic).with_source_code(NamedSource::new(display_name, source.to_string()))
}

/// Byte offset and length of `span` inside `source`, clamped to the file.
///
/// A stale or synthesized span must not panic the renderer, and a zero-length
/// span must still draw a caret, so the length floors at one byte.
fn clamped_label_offsets(span: rumoca_core::Span, source: &str) -> (usize, usize) {
    let start = span.start.0.min(source.len());
    let end = span.end.0.max(start + 1).min(source.len());
    (start, end.saturating_sub(start).max(1))
}

/// A note naming a label that lives in a different file than the report anchor.
///
/// [`rumoca_compile::compile::source_span_location`] yields the editor-protocol
/// [`TextPosition`](rumoca_core::text_position::TextPosition), whose line and
/// column are zero-based; a terminal `file:line:col` is one-based everywhere
/// else this compiler prints one, so both fields are shifted here.
fn cross_source_label_note(
    label: &rumoca_core::Label,
    source_map: &rumoca_core::SourceMap,
) -> String {
    let text = label.message.as_deref().unwrap_or("related location");
    match rumoca_compile::compile::source_span_location(source_map, label.span) {
        Some(location) => format!(
            "{text}: {}:{}:{}",
            display_source_name(&location.file_name),
            location.start.line + 1,
            location.start.character + 1
        ),
        None => match source_map.name(label.span.source) {
            Some(name) => format!("{text}: {}", display_source_name(name)),
            None => text.to_string(),
        },
    }
}

/// A failure with no source to draw: its code and message, and, when that is a
/// compiler bug rather than a stated fact, the note that says so.
fn build_compile_failure_unanchored_report(
    failure: &rumoca_compile::compile::ModelFailureDiagnostic,
    internal_note: Option<&str>,
) -> Report {
    let headline = match &failure.error_code {
        Some(code) => format!("[{code}] {}", failure.error),
        None => failure.error.clone(),
    };
    let message = match internal_note {
        Some(note) => format!("{headline}\n\n{note}"),
        None => headline,
    };
    Report::new(MietteDiagnostic::new(message).with_severity(Severity::Error))
}

fn display_source_name(file_name: &str) -> String {
    let path = Path::new(file_name);
    if path.is_absolute() {
        return file_name.to_string();
    }
    std::env::current_dir()
        .ok()
        .map(|cwd| cwd.join(path).display().to_string())
        .unwrap_or_else(|| file_name.to_string())
}
