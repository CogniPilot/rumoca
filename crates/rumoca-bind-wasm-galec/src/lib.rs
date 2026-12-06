//! Lazy GALEC / eFMI codegen addon for the rumoca WASM package.
//!
//! This is a SEPARATE `cdylib` sibling of `rumoca-bind-wasm`: the core
//! rumoca WASM binary (Modelica / template / simulation workflows) must NOT
//! grow the GALEC → eFMI Algorithm Code + embedded-C projection, so this
//! module carries it on its own and is loaded on demand only when a user
//! selects a GALEC codegen target. It mirrors the repo's lazy-diffsol-addon
//! (`rumoca-bind-wasm-diffsol`) and the layered core/rumoca/viz/live
//! packaging direction.
//!
//! It is a thin wasm boundary: [`render_galec`] compiles Modelica in-memory to
//! the canonical DAE + Flat model, then delegates to the shared
//! the checked `rumoca-phase-galec` projection and the generic
//! `rumoca-phase-codegen` Algorithm Code template surface used by the CLI and
//! LSP.

use std::collections::BTreeMap;

use lsp_types::{Position, Url};
use rumoca_compile::codegen::targets::{TargetBundle, TargetTemplateIr, TargetTemplateSource};
use rumoca_compile::source_roots::decode_source_root_snapshot;
use rumoca_compile::{Session, SessionConfig};
use rumoca_core::{PhaseError, SourceMap};
use rumoca_phase_parse_galec::parse as parse_galec;
use rumoca_tool_lsp_galec::{compute_diagnostics, navigation};
use serde_json::{Value, json};
use wasm_bindgen::prelude::*;

const GALEC_TARGET: &str = "galec";
const GALEC_PRODUCTION_TARGET: &str = "galec-production";
const EMBEDDED_C_GALEC_TARGET: &str = "embedded-c-galec";
/// Whether rendered sources reach rumoca's embedded numerics ([`set_numerics`]).
static NUMERICS: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Put rumoca's embedded numerics packages (`Rumoca.*`) on the path of the
/// sources rendered after this call. Off by default (SPEC_0055 NUM-030).
#[wasm_bindgen]
pub fn set_numerics(enabled: bool) {
    NUMERICS.store(enabled, std::sync::atomic::Ordering::Relaxed);
}

/// Initialize the panic hook for readable console errors (mirrors the core
/// binding and the diffsol addon).
#[wasm_bindgen(start)]
pub fn init() {
    #[cfg(feature = "console_error_panic_hook")]
    console_error_panic_hook::set_once();
}

/// Compile the workspace Modelica sources, project the model named
/// `model_name` to GALEC, and return the rendered artifacts as a JSON string.
///
/// `workspace_sources` is a JSON object mapping each document path to its
/// Modelica text (`{ "<path>": "<content>", … }`) — the SAME map the core
/// binding compiles with, so a model spanning several files (imports, a
/// library, a non-active file) projects to GALEC exactly as it compiles for
/// every other target. `target` is one of `galec`, `galec-production`,
/// `embedded-c-galec`.
///
/// Success shape:
/// ```json
/// { "ok": true, "target": "<target>", "model_identifier": "<id>",
///   "alg": "<.alg text>", "c_header": "<.h text or empty>",
///   "c_source": "<.c text or empty>" }
/// ```
/// The `c_header`/`c_source` fields are empty strings for the `galec` target
/// (Algorithm Code only). Failure shape: `{ "ok": false, "error": "<msg>" }`.
#[wasm_bindgen]
pub fn render_galec(workspace_sources: &str, model_name: &str, target: &str) -> String {
    render_galec_response(render_galec_impl(
        workspace_sources,
        model_name,
        target,
        None,
    ))
}

/// Render with a compiler-issued portable source-root snapshot.
/// Invalid snapshots are refused before model compilation.
#[wasm_bindgen]
pub fn render_galec_with_source_roots_binary(
    workspace_sources: &str,
    model_name: &str,
    target: &str,
    source_roots: &[u8],
) -> String {
    render_galec_response(render_galec_impl(
        workspace_sources,
        model_name,
        target,
        Some(source_roots),
    ))
}

fn render_galec_response(result: Result<Value, String>) -> String {
    let value = match result {
        Ok(value) => value,
        Err(error) => json!({ "ok": false, "error": error }),
    };
    // A `serde_json::Value` built from strings always serializes; fall back to
    // a hand-built error string on the impossible failure so the contract
    // (always a JSON string) still holds.
    serde_json::to_string(&value).unwrap_or_else(|error| {
        format!("{{\"ok\":false,\"error\":\"response serialization failed: {error}\"}}")
    })
}

/// Compute GALEC `.alg` LSP diagnostics and return them as JSON.
#[wasm_bindgen]
pub fn galec_diagnostics(source: &str, file_name: &str) -> String {
    serialize_language_response(&compute_diagnostics(source, file_name))
}

/// Return GALEC hover information for a UTF-16 LSP position, or `null`.
#[wasm_bindgen]
pub fn galec_hover(source: &str, file_name: &str, line: u32, character: u32) -> String {
    let hover = navigation::hover(source, file_name, Position { line, character });
    serialize_language_response(&hover)
}

/// Return the GALEC definition location for a UTF-16 LSP position, or `null`.
#[wasm_bindgen]
pub fn galec_definition(
    source: &str,
    file_name: &str,
    uri: &str,
    line: u32,
    character: u32,
) -> String {
    let definition = Url::parse(uri).ok().and_then(|url| {
        navigation::goto_definition(source, file_name, url, Position { line, character })
    });
    serialize_language_response(&definition)
}

/// Parse an edited GALEC `.alg` block and render GALEC-derived C files.
///
/// This is the editor-owned second step for the docs/playground flow:
/// Modelica projection produces editable `.alg`; this function consumes the
/// current `.alg` text and emits `.h`/`.c` without re-reading the Modelica
/// source. It is intentionally source-only: the eFMI container and Production
/// Code manifests remain the native CLI packaging step.
#[wasm_bindgen]
pub fn render_galec_c_from_alg(
    alg_source: &str,
    file_name: &str,
    model_name: &str,
    target: &str,
) -> String {
    let value = match render_galec_c_from_alg_impl(alg_source, file_name, model_name, target) {
        Ok(value) => value,
        Err(error) => json!({ "ok": false, "error": error }),
    };
    serde_json::to_string(&value).unwrap_or_else(|error| {
        format!("{{\"ok\":false,\"error\":\"response serialization failed: {error}\"}}")
    })
}

fn serialize_language_response<T: serde::Serialize>(value: &T) -> String {
    serde_json::to_string(value)
        .unwrap_or_else(|error| format!("{{\"error\":\"JSON serialization failed: {error}\"}}"))
}

fn render_galec_c_from_alg_impl(
    alg_source: &str,
    file_name: &str,
    model_name: &str,
    target: &str,
) -> Result<Value, String> {
    let checked = parse_galec(alg_source, file_name)
        .map_err(|error| format!("GALEC parse error: {error}"))?;
    // Attribute the two distinct refusals separately (SPEC_0008): a target
    // that is not a GALEC target at all, versus the Algorithm-Code-only
    // `galec` target, which is a GALEC target but emits no C.
    if !is_galec_target(target) {
        return Err(unknown_target_error(target));
    }
    if !matches!(target, EMBEDDED_C_GALEC_TARGET | GALEC_PRODUCTION_TARGET) {
        return Err(format!("target `{target}` does not emit C files"));
    }
    let model_id = model_name.replace('.', "_");
    // Render the REQUESTED target's C templates: each GALEC C target owns its
    // conformance banner, so rendering `galec-production` through the
    // `embedded-c-galec` bundle would stamp the "NOT an eFMI Production Code
    // container" claim onto Production Code files.
    let bundle = TargetBundle::builtin(target)
        .ok_or_else(|| format!("missing built-in target `{target}`"))?;
    let artifact = SourceArtifactFacts {
        generated_at: "1970-01-01T00:00:00Z",
        generation_tool: "rumoca wasm edited Algorithm Code",
        identities: BTreeMap::new(),
        checksums: BTreeMap::new(),
    };
    let header = bundle
        .template_source("model.h.jinja")
        .map_err(|error| error.to_string())?;
    let source = bundle
        .template_source("model.c.jinja")
        .map_err(|error| error.to_string())?;
    // The C targets print from the block's Solve refinement (#483), refused
    // with a typed error before any file is rendered.
    let manifest = bundle.parse_manifest().map_err(|error| error.to_string())?;
    let refined = refine(&edited_package(&checked)?, &manifest)?;
    // An edited block carries no start values, so it renders from the
    // checked-block view (as before) plus its Solve refinement.
    let sources = SourceMap::new();
    let render = |template: &str| {
        rumoca_phase_codegen::render_checked_algorithm_block_template_with_solve(
            &checked, &refined, &sources, &artifact, template, &model_id,
        )
        .map_err(|error| error.to_string())
    };
    let c_header = render(header.as_ref())?;
    let c_source = render(source.as_ref())?;
    Ok(json!({
        "ok": true,
        "target": target,
        "model_identifier": model_id,
        "c_header": c_header,
        "c_source": c_source,
    }))
}

fn render_galec_impl(
    workspace_sources: &str,
    model_name: &str,
    target: &str,
    source_roots: Option<&[u8]>,
) -> Result<Value, String> {
    // 1. Load every workspace document into an in-memory Session, then compile
    //    the requested (resolved) model across all of them — a model defined in
    //    or importing a non-active file compiles just as the core binding's
    //    workspace compile does.
    let documents: BTreeMap<String, String> = serde_json::from_str(workspace_sources)
        .map_err(|error| format!("invalid workspace sources JSON: {error}"))?;
    if documents.is_empty() {
        return Err("no Modelica sources were provided".to_owned());
    }
    let mut session = Session::new(SessionConfig {
        user_numerics: NUMERICS.load(std::sync::atomic::Ordering::Relaxed),
        ..SessionConfig::default()
    });
    let mut source_map = SourceMap::new();
    if let Some(bytes) = source_roots {
        let parsed = decode_source_root_snapshot(bytes)
            .map_err(|error| format!("invalid source-root cache: {error:#}"))?;
        session.add_in_memory_parsed_batch(parsed);
    }
    for (path, content) in &documents {
        source_map.add(path, content);
        session
            .add_document(path, content)
            .map_err(|error| format!("failed to load `{path}`: {error}"))?;
    }
    while session
        .load_next_embedded_package()
        .map_err(|error| format!("embedded package: {error:#}"))?
        .is_some()
    {}
    let result = session
        .compile_model_dae_strict_reachable_uncached_with_recovery(model_name)
        .map_err(|error| format!("compilation error: {error}"))?;

    // 2. Delegate to the shared identity-free renderer (validates the target,
    //    projects to GALEC, and renders the .alg + C with the target's
    //    conformance header). GALEC identifiers/C names cannot contain dots.
    let model_id = model_name.replace('.', "_");
    let sources = render_checked_sources(
        &result.dae,
        result.source_map.as_ref().unwrap_or(&source_map),
        &model_id,
        target,
    )?;

    Ok(json!({
        "ok": true,
        "target": target,
        // The file-system-safe identifier the projection and the C `#include`
        // both use (dots -> underscores). The web layer names the .alg/.h/.c
        // files with THIS so the generated `#include "<id>.h"` resolves; naming
        // them by the bare model leaf breaks C compilation for a package-
        // qualified model (e.g. `MyLib.Demo` -> include `MyLib_Demo.h`).
        "model_identifier": model_id,
        "alg": sources.alg,
        "c_header": sources.c_header,
        "c_source": sources.c_source,
    }))
}

#[derive(serde::Serialize)]
struct SourceArtifactFacts {
    generated_at: &'static str,
    generation_tool: &'static str,
    identities: BTreeMap<String, String>,
    checksums: BTreeMap<String, String>,
}

struct RenderedSources {
    alg: String,
    c_header: String,
    c_source: String,
}

/// Whether `target` is one of the GALEC codegen targets.
fn is_galec_target(target: &str) -> bool {
    matches!(
        target,
        GALEC_TARGET | GALEC_PRODUCTION_TARGET | EMBEDDED_C_GALEC_TARGET
    )
}

/// The SPEC_0008-shaped refusal for a target this addon does not project:
/// name the rejected value AND the admissible set, so a caller can fix the
/// request without reading the source.
fn unknown_target_error(target: &str) -> String {
    format!(
        "'{target}' is not a GALEC codegen target \
         (expected {GALEC_TARGET}, {GALEC_PRODUCTION_TARGET}, or {EMBEDDED_C_GALEC_TARGET})"
    )
}

/// Render every projection diagnostic under one attributed heading, one per
/// line, so the JSON `error` string states WHAT was refused (the projection)
/// before listing the collected `EGT0xx` reasons.
fn projection_rejected_error(
    diagnostics: &[rumoca_phase_galec::GalecTargetError],
    source_map: &SourceMap,
) -> String {
    let detail = diagnostics
        .iter()
        .map(|error| {
            let diagnostic = error.to_diagnostic();
            let code = diagnostic.code.as_deref().unwrap_or("EGT000");
            let location = diagnostic
                .labels
                .iter()
                .find(|label| label.primary)
                .and_then(|label| {
                    rumoca_compile::compile::source_span_location(source_map, label.span)
                })
                .map(|location| {
                    format!(
                        "{}:{}:{}: ",
                        location.file_name,
                        location.start.line.saturating_add(1),
                        location.start.character.saturating_add(1)
                    )
                })
                .unwrap_or_default();
            format!("  - {location}[{code}] {}", diagnostic.message)
        })
        .collect::<Vec<_>>()
        .join("\n");
    format!("GALEC projection rejected the model:\n{detail}")
}

fn render_checked_sources(
    dae: &rumoca_compile::compile::Dae,
    source_map: &SourceMap,
    model_id: &str,
    target: &str,
) -> Result<RenderedSources, String> {
    if !is_galec_target(target) {
        return Err(unknown_target_error(target));
    }
    let bundle = TargetBundle::builtin(target)
        .ok_or_else(|| format!("missing built-in target `{target}`"))?;
    let manifest = bundle.parse_manifest().map_err(|error| error.to_string())?;
    let package = rumoca_phase_galec::lower_to_algorithm_code(
        &rumoca_phase_galec::GalecInput::new(dae, model_id),
        &rumoca_phase_galec::GalecOptions::default(),
    )
    .map_err(|diagnostics| projection_rejected_error(&diagnostics, source_map))?;
    let artifact = SourceArtifactFacts {
        generated_at: "1970-01-01T00:00:00Z",
        generation_tool: "rumoca wasm source preview",
        identities: BTreeMap::new(),
        checksums: BTreeMap::new(),
    };
    let mut rendered = RenderedSources {
        alg: String::new(),
        c_header: String::new(),
        c_source: String::new(),
    };
    // An `algorithm-block` target prints its C from the package's Solve
    // refinement (#483), refused with a typed error before any file is
    // rendered. The manifest's IR decides, not the target's name.
    let c_renderer = if manifest.ir == TargetTemplateIr::AlgorithmBlock {
        Some(solve_renderer(&package, &manifest, source_map)?)
    } else {
        None
    };
    for file in &manifest.files {
        let extension = std::path::Path::new(&file.path)
            .extension()
            .and_then(|value| value.to_str());
        if !matches!(extension, Some("alg" | "h" | "c")) {
            continue;
        }
        let source = bundle
            .template_source(&file.template)
            .map_err(|error| error.to_string())?;
        let content = match (&c_renderer, extension) {
            (Some(renderer), Some("h" | "c")) => {
                renderer.render_with_name_and_artifact(source.as_ref(), model_id, &artifact)
            }
            _ => rumoca_phase_codegen::render_algorithm_code_template_with_artifact(
                &package,
                &artifact,
                source.as_ref(),
                model_id,
            ),
        }
        .map_err(|error| error.to_string())?;
        match extension {
            Some("alg") => rendered.alg = content,
            Some("h") => rendered.c_header = content,
            Some("c") => rendered.c_source = content,
            _ => {}
        }
    }
    Ok(rendered)
}

/// The renderer for a C target: the package's refinement under the target's
/// arithmetic profile, refused with a typed error before any output.
fn solve_renderer(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    manifest: &rumoca_compile::codegen::targets::TargetManifest,
    sources: &SourceMap,
) -> Result<rumoca_compile::codegen::AlgorithmCodeTemplateRenderer, String> {
    let block = refine(package, manifest)?;
    rumoca_compile::codegen::AlgorithmCodeTemplateRenderer::with_solve_block(
        package, &block, sources,
    )
    .map_err(|error| error.to_string())
}

/// A package's refinement under the target's arithmetic profile, refused
/// with a typed error before any output.
fn refine(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    manifest: &rumoca_compile::codegen::targets::TargetManifest,
) -> Result<rumoca_ir_solve::SolveAlgorithmBlock, String> {
    let profile = manifest
        .algorithm_block_profile()
        .map_err(|error| error.to_string())?;
    rumoca_phase_solve::lower_algorithm_block(package, profile)
        .map_err(|error| format!("Solve refinement refused the block before any output: {error}"))
}

/// The package of an edited `.alg` block: its clock reference is the
/// `clockSamplePeriod<n>` constant the projection appends, else its first
/// constant or tunable parameter.
fn edited_package(
    checked: &rumoca_ir_galec::package::CheckedAlgorithmBlock,
) -> Result<rumoca_ir_galec::package::AlgorithmCodePackage, String> {
    use rumoca_ir_galec::ast::{InterfaceKind, ProtectedKind};
    let block = checked.block().clone();
    let constants = block
        .protected
        .iter()
        .filter(|entity| matches!(entity.kind, ProtectedKind::Constant))
        .map(|entity| entity.decl.name.lexeme().to_owned());
    let tunables = block
        .interface
        .iter()
        .filter(|variable| matches!(variable.kind, InterfaceKind::TunableParameter))
        .map(|variable| variable.decl.name.lexeme().to_owned());
    let candidates = constants.chain(tunables).collect::<Vec<_>>();
    let clock = candidates
        .iter()
        .rfind(|name| name.starts_with("clockSamplePeriod"))
        .or_else(|| candidates.first())
        .cloned()
        .ok_or_else(|| "the edited block declares no clock period to refine against".to_owned())?;
    let declarations = block.interface.len() + block.protected.len();
    rumoca_ir_galec::package::AlgorithmCodePackage::construct(
        block,
        vec![None; declarations],
        &clock,
    )
    .map_err(|error| format!("the edited block is not a valid package: {error:?}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    const EMBEDDED_C_GALEC_CONFORMANCE_LINES: &[&str] = &["GALEC-derived embedded C export"];
    const PRODUCTION_CONFORMANCE_LINES: &[&str] = &["eFMI Production Code export"];
    const PRODUCTION_CONFORMANCE_SUMMARY: &str = "eFMI Production Code export";

    /// Fixed-sample discrete model admissible for GALEC projection (mirrors
    /// the `rumoca-compile` galec facade fixture).
    const DISCRETE_SOURCE: &str = r#"
model GalecWasmDemo
  constant Real samplePeriod = 0.001;
  parameter Real gain = 2.0;
  discrete Integer count(start = 0);
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = gain * count;
  end when;
end GalecWasmDemo;
"#;

    fn parse(json: &str) -> Value {
        serde_json::from_str(json).expect("render_galec must return valid JSON")
    }

    /// A single-document workspace-sources map (the JSON object `render_galec`
    /// takes): `{ "<path>": "<content>" }`.
    fn workspace(path: &str, source: &str) -> String {
        json!({ path: source }).to_string()
    }

    fn line_character_for(source: &str, needle: &str, offset_in_needle: usize) -> (u32, u32) {
        let offset = source.find(needle).expect("needle present") + offset_in_needle;
        let prefix = &source[..offset];
        let line = prefix.bytes().filter(|byte| *byte == b'\n').count() as u32;
        let character = prefix
            .rsplit_once('\n')
            .map_or(prefix.len(), |(_, tail)| tail.len()) as u32;
        (line, character)
    }

    #[test]
    fn galec_source_root_snapshot_supplies_the_authored_function() {
        let library = "package Imported function twice input Real x; output Real y; algorithm y := 2*x; end twice; model Broken extends Missing; end Broken; end Imported;";
        let bytes = rumoca_compile::source_roots::encode_source_root_snapshot(&[(
            "library/Imported.mo".to_owned(),
            library.to_owned(),
        )])
        .unwrap();
        let source = DISCRETE_SOURCE.replace("gain * count", "Imported.twice(count)");
        let documents = workspace("input.mo", &source);
        let missing = parse(&render_galec(
            &documents,
            "GalecWasmDemo",
            GALEC_PRODUCTION_TARGET,
        ));
        assert_eq!(
            missing["ok"], false,
            "a missing authored library must not resolve"
        );
        let imported = parse(&render_galec_with_source_roots_binary(
            &documents,
            "GalecWasmDemo",
            GALEC_PRODUCTION_TARGET,
            &bytes,
        ));
        assert_eq!(imported["ok"], true, "{imported}");
        let selected_invalid = parse(&render_galec_with_source_roots_binary(
            &documents,
            "Imported.Broken",
            GALEC_PRODUCTION_TARGET,
            &bytes,
        ));
        assert_eq!(
            selected_invalid["ok"], false,
            "reachable invalid sources must remain refused"
        );
        assert!(
            selected_invalid["error"]
                .as_str()
                .is_some_and(|error| error.starts_with("compilation error:")),
            "the selected invalid class must fail compilation before target projection: {selected_invalid}"
        );

        assert!(
            imported["alg"]
                .as_str()
                .is_some_and(|text| text.contains("DoStep"))
        );
        assert!(
            imported["c_source"]
                .as_str()
                .is_some_and(|text| text.contains("_dostep("))
        );
    }

    #[test]
    fn galec_source_root_snapshot_rejects_corrupt_or_empty_bytes() {
        for bytes in [&[][..], &[0, 1, 2][..]] {
            let refused = parse(&render_galec_with_source_roots_binary(
                &workspace("input.mo", DISCRETE_SOURCE),
                "GalecWasmDemo",
                GALEC_TARGET,
                bytes,
            ));
            assert_eq!(refused["ok"], false, "{refused}");
            assert!(
                refused["error"]
                    .as_str()
                    .is_some_and(|text| text.contains("invalid source-root cache"))
            );
        }
    }

    #[test]
    fn a_source_that_names_an_embedded_package_renders_when_asked_for() {
        let source = DISCRETE_SOURCE.replace(
            "gain * count",
            "Rumoca.MathUtilities.clip(gain * count, 0, 10)",
        );
        assert_ne!(source, DISCRETE_SOURCE);
        let render = || {
            parse(&render_galec(
                &workspace("input.mo", &source),
                "GalecWasmDemo",
                GALEC_PRODUCTION_TARGET,
            ))
        };
        let refused = render();
        assert_eq!(refused["ok"], false, "off by default: {refused}");
        set_numerics(true);
        let value = render();
        set_numerics(false);
        assert_eq!(value["ok"], true, "{value}");
    }

    #[test]
    fn galec_target_returns_alg_only() {
        let value = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            GALEC_TARGET,
        ));
        assert_eq!(value["ok"], true, "{value}");
        assert_eq!(value["target"], GALEC_TARGET);
        assert!(
            value["alg"]
                .as_str()
                .is_some_and(|alg| alg.contains("DoStep")),
            "alg should carry the DoStep method: {value}"
        );
        assert_eq!(value["c_header"], "");
        assert_eq!(value["c_source"], "");
    }

    #[test]
    fn embedded_c_target_renders_c_with_not_a_container_header() {
        let value = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            EMBEDDED_C_GALEC_TARGET,
        ));
        assert_eq!(value["ok"], true, "{value}");
        let header = value["c_header"].as_str().expect("c_header string");
        let source = value["c_source"].as_str().expect("c_source string");
        assert!(header.contains("GalecWasmDemoState"), "{header}");
        assert!(source.contains("_dostep("), "{source}");
        assert!(
            header.contains(EMBEDDED_C_GALEC_CONFORMANCE_LINES[0]),
            "embedded-c header must self-describe as NOT a container: {header}"
        );
    }

    #[test]
    fn production_target_renders_c_with_production_conformance_header() {
        let value = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            GALEC_PRODUCTION_TARGET,
        ));
        assert_eq!(value["ok"], true, "{value}");
        let header = value["c_header"].as_str().expect("c_header string");
        let source = value["c_source"].as_str().expect("c_source string");
        assert!(
            header.contains(PRODUCTION_CONFORMANCE_LINES[0]),
            "production header must claim the PC representation: {header}"
        );
        assert!(
            source.contains(PRODUCTION_CONFORMANCE_SUMMARY),
            "production source must carry the PC summary: {source}"
        );
        assert!(
            !header.contains("NOT an eFMI Production Code container"),
            "the embedded-c NOT-a-container claim must not leak into production: {header}"
        );
    }

    #[test]
    fn unknown_target_is_a_loud_error() {
        let value = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            "not-a-galec-target",
        ));
        assert_eq!(value["ok"], false);
        assert!(
            value["error"]
                .as_str()
                .is_some_and(|error| error.contains("not a GALEC codegen target")),
            "{value}"
        );
    }

    #[test]
    fn galec_lsp_diagnostics_reports_parse_errors() {
        let value = parse(&galec_diagnostics("block Bad\nend Other;\n", "bad.alg"));
        let diagnostics = value.as_array().expect("diagnostics array");
        assert_eq!(diagnostics.len(), 1, "{value}");
        assert_eq!(diagnostics[0]["source"], "rumoca-galec");
        assert!(
            diagnostics[0]["message"]
                .as_str()
                .is_some_and(|message| !message.is_empty()),
            "{value}"
        );
    }

    #[test]
    fn galec_lsp_hover_and_definition_are_json() {
        let value = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            GALEC_TARGET,
        ));
        let alg = value["alg"].as_str().expect("alg string");
        assert!(
            parse(&galec_diagnostics(alg, "GalecWasmDemo.alg"))
                .as_array()
                .is_some_and(Vec::is_empty),
            "generated GALEC must diagnose cleanly"
        );
        let (line, character) = line_character_for(alg, "self.count :=", "self.".len());

        let hover = parse(&galec_hover(alg, "GalecWasmDemo.alg", line, character));
        assert!(
            hover["contents"].to_string().contains("Integer"),
            "hover should describe the protected count state: {hover}"
        );

        let definition = parse(&galec_definition(
            alg,
            "GalecWasmDemo.alg",
            "file:///GalecWasmDemo.alg",
            line,
            character,
        ));
        assert!(
            definition["range"].is_object(),
            "definition should return a scalar LSP location: {definition}"
        );
    }

    #[test]
    fn both_c_paths_print_from_the_solve_refinement() {
        // #483: every wasm C entry point renders DAE -> GALEC -> Solve IR -> C;
        // the bit-31 fault flag exists only in the Solve-printed bodies.
        for target in [EMBEDDED_C_GALEC_TARGET, GALEC_PRODUCTION_TARGET] {
            let value = parse(&render_galec(
                &workspace("input.mo", DISCRETE_SOURCE),
                "GalecWasmDemo",
                target,
            ));
            assert!(
                value["c_source"]
                    .as_str()
                    .is_some_and(|source| source.contains(&galec_fault_macro())),
                "{target}: {value}"
            );
        }
        let alg = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            GALEC_TARGET,
        ))["alg"]
            .as_str()
            .expect("alg string")
            .to_owned();
        let edited = parse(&render_galec_c_from_alg(
            &alg,
            "GalecWasmDemo.alg",
            "GalecWasmDemo",
            EMBEDDED_C_GALEC_TARGET,
        ));
        assert!(
            edited["c_source"]
                .as_str()
                .is_some_and(|source| source.contains(&galec_fault_macro())),
            "{edited}"
        );
    }

    #[test]
    fn an_edited_block_the_refinement_refuses_renders_no_c() {
        // Negative control: GALEC's checker admits `Real ^ Integer`, but the
        // reference evaluator does not, so Solve refuses it before any file.
        let alg = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            GALEC_TARGET,
        ))["alg"]
            .as_str()
            .expect("alg string")
            .replace(
                "self.y := self.gain * real(self.count);",
                "self.y := self.gain ^ 2;",
            );
        assert!(alg.contains("self.gain ^ 2"), "the edit must apply:\n{alg}");
        let value = parse(&render_galec_c_from_alg(
            &alg,
            "GalecWasmDemo.alg",
            "GalecWasmDemo",
            EMBEDDED_C_GALEC_TARGET,
        ));
        assert_eq!(value["ok"], false, "{value}");
        assert!(
            value["error"]
                .as_str()
                .is_some_and(|error| error.contains("Solve refinement refused")),
            "{value}"
        );
        assert!(value.get("c_source").is_none(), "{value}");
    }

    #[test]
    fn edited_alg_text_renders_c_without_modelica_source() {
        let value = parse(&render_galec(
            &workspace("input.mo", DISCRETE_SOURCE),
            "GalecWasmDemo",
            GALEC_TARGET,
        ));
        let alg = value["alg"].as_str().expect("alg string");
        let c = parse(&render_galec_c_from_alg(
            alg,
            "GalecWasmDemo.alg",
            "GalecWasmDemo",
            EMBEDDED_C_GALEC_TARGET,
        ));
        assert_eq!(c["ok"], true, "{c}");
        assert!(
            c["c_header"]
                .as_str()
                .is_some_and(|header| header.contains("GalecWasmDemoState")),
            "{c}"
        );
        assert!(
            c["c_source"]
                .as_str()
                .is_some_and(|source| source.contains("_dostep(")),
            "{c}"
        );
    }

    /// A model spanning several workspace files projects to GALEC exactly as it
    /// compiles for every other target — the addon loads all documents, not
    /// just one (regression for the single-active-document gap).
    #[test]
    fn model_spanning_multiple_files_projects() {
        let library = r#"
within Demo;
model Gain
  parameter Real k = 2.0;
end Gain;
"#;
        let top = r#"
within Demo;
model Counter
  extends Demo.Gain;
  constant Real samplePeriod = 0.001;
  discrete Integer count(start = 0);
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = k * count;
  end when;
end Counter;
"#;
        let sources = json!({
            "Demo/Gain.mo": library,
            "Demo/Counter.mo": top,
        })
        .to_string();
        let value = parse(&render_galec(&sources, "Demo.Counter", GALEC_TARGET));
        assert_eq!(value["ok"], true, "multi-file model must project: {value}");
        assert_eq!(value["model_identifier"], "Demo_Counter");
        assert!(
            value["alg"]
                .as_str()
                .is_some_and(|alg| alg.contains("DoStep")),
            "{value}"
        );
    }

    #[test]
    fn empty_workspace_is_a_loud_error() {
        let value = parse(&render_galec("{}", "GalecWasmDemo", GALEC_TARGET));
        assert_eq!(value["ok"], false);
        assert!(
            value["error"]
                .as_str()
                .is_some_and(|error| error.contains("no Modelica sources")),
            "{value}"
        );
    }

    #[test]
    fn continuous_model_is_rejected_with_projection_diagnostics() {
        let source = r#"
model ContinuousDemo
  Real x(start = 1.0);
  parameter Real k = 2.0;
equation
  der(x) = -k * x;
end ContinuousDemo;
"#;
        let value = parse(&render_galec(
            &workspace("input.mo", source),
            "ContinuousDemo",
            GALEC_TARGET,
        ));
        assert_eq!(value["ok"], false);
        assert!(
            value["error"]
                .as_str()
                .is_some_and(|error| error.contains("projection rejected")),
            "{value}"
        );
    }

    #[test]
    fn projection_diagnostic_keeps_code_and_source_location() {
        let source = "model A\n  Real x;\nend A;\n";
        let mut source_map = SourceMap::new();
        let source_id = source_map.add("models/A.mo", source);
        let error = rumoca_phase_galec::GalecTargetError::UnsupportedFeature {
            feature: "test-feature".to_owned(),
            detail: "test refusal".to_owned(),
            span: Some(rumoca_core::Span::from_offsets(source_id, 10, 14)),
        };

        let rendered = projection_rejected_error(&[error], &source_map);
        assert!(rendered.contains("[EGT017]"), "{rendered}");
        assert!(rendered.contains("models/A.mo:2:3"), "{rendered}");
    }

    /// The C fault macro's name. It is spelled in parts because the source
    /// scan for `RUMOCA_*` environment variables treats a quoted whole name
    /// as one.
    fn galec_fault_macro() -> String {
        ["RUMOCA", "GALEC_FAULT"].join("_")
    }
}
