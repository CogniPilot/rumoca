//! High-level API for compiling Modelica models to DAE representations.
//!
//! This module provides a clean, ergonomic interface for using rumoca as a library.
//! The main entry point is the [`Compiler`] struct, which uses a builder pattern
//! for configuration.
//!
//! # Examples
//!
//! Basic usage:
//!
//! ```ignore
//! use rumoca::Compiler;
//!
//! let result = Compiler::new()
//!     .model("MyModel")
//!     .compile_file("model.mo")?;
//! ```
//!
//! Compiling from a string:
//!
//! ```ignore
//! use rumoca::Compiler;
//!
//! let modelica_code = r#"
//!     model Integrator
//!         Real x(start=0);
//!     equation
//!         der(x) = 1;
//!     end Integrator;
//! "#;
//!
//! let result = Compiler::new()
//!     .model("Integrator")
//!     .compile_str(modelica_code, "Integrator.mo")?;
//! ```

use std::fs;
use std::path::Path;
use std::sync::Arc;

use rumoca_compile::analysis as dae_analysis;
use rumoca_compile::codegen::{
    CodegenError, SolveTemplateRenderer, render_ast_template_with_name, render_dae_template,
    render_dae_template_with_name, render_flat_template_with_dae,
};
use rumoca_compile::compile::{
    Dae, DaeCompilationResult as CompileDaeCompilationResult, FlatModel, ParsedSourceRootLoad,
    SemanticDiagnosticsMode, Session, SessionConfig, SourceRootKind, StrictCompilation,
    StrictCompileFailure, VariableRole,
};
use rumoca_compile::parsing::StoredDefinition;
use rumoca_compile::source_roots::{
    PackageLayoutError, canonical_path_key, parse_source_root_for_selection,
    parse_source_root_with_cache, render_source_root_status_message, resolve_source_root_cache_dir,
    source_root_source_set_key,
};
use rumoca_core::DiagnosticSeverity;
use rumoca_phase_resolve::ResolvedTree;
use rumoca_sim::{lower_solve_package, lower_solve_problem};

use crate::error::CompilerError;

mod experiment_models;
mod libraries;
pub(crate) mod scene;
use libraries::SourceRootLoadMode;
pub(crate) mod solve_model;
mod strict_sources;
use strict_sources::local_compile_unit_siblings;

#[cfg(test)]
mod tuple_calls_tests;

/// Result of a successful compilation.
#[derive(Debug)]
pub struct CompilationResult {
    /// The DAE representation.
    pub dae: Arc<Dae>,
    /// Detailed continuous balance inputs validated during DAE construction.
    pub balance_detail: dae_analysis::BalanceDetail,
    /// The flat model (intermediate).
    pub flat: FlatModel,
    /// The resolved tree (intermediate, before instantiation and typechecking).
    pub resolved: ResolvedTree,
    /// Cached solve-template renderer (scalarized DAE + lowered solve
    /// problem, as typed template values). Building it dominates target
    /// generation on large models and a multi-file target renders several
    /// strings against the same input.
    solve_template_renderer: std::sync::OnceLock<SolveTemplateRenderer>,
    /// Cached Solve view with its artifacts and no DAE entry, for targets
    /// that read Solve but not the DAE.
    solve_template_renderer_without_dae:
        std::sync::OnceLock<Result<SolveTemplateRenderer, CompilerError>>,
}

#[derive(Clone, Copy)]
struct DaeCounts {
    states: usize,
    algebraics: usize,
    parameters: usize,
    constants: usize,
    inputs: usize,
    outputs: usize,
    continuous_equations: usize,
}

fn dae_counts(model: &Dae) -> DaeCounts {
    model.inspect(|view| {
        let mut counts = DaeCounts {
            states: 0,
            algebraics: 0,
            parameters: 0,
            constants: 0,
            inputs: 0,
            outputs: 0,
            continuous_equations: view.continuous_equation_count(),
        };
        for (_, variable) in view.variables() {
            match variable.role() {
                VariableRole::State => counts.states += 1,
                VariableRole::Algebraic => counts.algebraics += 1,
                VariableRole::Parameter => counts.parameters += 1,
                VariableRole::Constant => counts.constants += 1,
                VariableRole::Input => counts.inputs += 1,
                VariableRole::Output => counts.outputs += 1,
                VariableRole::DiscreteReal | VariableRole::DiscreteValue => {}
            }
        }
        counts
    })
}

/// Lean result of a successful DAE-only compilation.
pub type DaeCompilationResult = CompileDaeCompilationResult;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TemplateIr {
    Dae,
    Solve,
    Flat,
    Ast,
}

fn build_solve_template_renderer(
    dae_model: &Dae,
    with_dae: bool,
) -> Result<SolveTemplateRenderer, CompilerError> {
    let package = lower_solve_package(dae_model)
        .map_err(|err| CompilerError::TemplateError(CodegenError::template(err.to_string())))?;
    rumoca_sim::report_solve_lowering_warnings(&package.warnings);
    let artifacts = package
        .executable_artifacts()
        .map_err(|err| CompilerError::TemplateError(CodegenError::template(err.to_string())))?;
    solve_renderer_from_lowered_package(
        package.problem,
        artifacts,
        package.pure_calls,
        with_dae.then_some(dae_model),
    )
}

/// Render the Solve problem and typed call table already issued by lowering.
pub(crate) fn solve_renderer_from_lowered_package(
    problem: rumoca_ir_solve::SolveProblem,
    artifacts: rumoca_ir_solve::SolveArtifacts,
    pure_calls: rumoca_ir_solve::SolvePureCallTable,
    dae: Option<&Dae>,
) -> Result<SolveTemplateRenderer, CompilerError> {
    match dae {
        Some(dae) => {
            SolveTemplateRenderer::new_owned_with_dae_and_calls(problem, artifacts, pure_calls, dae)
        }
        None => SolveTemplateRenderer::new_owned_with_calls(problem, artifacts, pure_calls, ""),
    }
    .map_err(CompilerError::TemplateError)
}

impl CompilationResult {
    /// The source map every source diagnostic about this model renders against.
    pub(crate) fn source_map(&self) -> &rumoca_core::SourceMap {
        &self.resolved.inner().source_map
    }

    pub fn new(
        dae: Arc<Dae>,
        balance_detail: dae_analysis::BalanceDetail,
        flat: FlatModel,
        resolved: ResolvedTree,
    ) -> Self {
        Self {
            dae,
            balance_detail,
            flat,
            resolved,
            solve_template_renderer: std::sync::OnceLock::new(),
            solve_template_renderer_without_dae: std::sync::OnceLock::new(),
        }
    }

    /// Render the DAE using a template file.
    pub fn render_template(&self, template_path: &str) -> Result<String, CompilerError> {
        let template_content = fs::read_to_string(template_path)
            .map_err(|e| CompilerError::io_error(template_path, e.to_string()))?;

        self.render_template_str(&template_content)
    }

    /// Render the DAE using a template string.
    pub fn render_template_str(&self, template: &str) -> Result<String, CompilerError> {
        render_dae_template(&self.dae, template).map_err(CompilerError::TemplateError)
    }

    /// Render the DAE using a template string with an explicit model name.
    ///
    /// The model name is exposed as `model_name` in the template context.
    pub fn render_template_str_with_name(
        &self,
        template: &str,
        model_name: &str,
    ) -> Result<String, CompilerError> {
        render_dae_template_with_name(&self.dae, template, model_name)
            .map_err(CompilerError::TemplateError)
    }

    pub fn render_template_str_with_name_and_ir(
        &self,
        template: &str,
        model_name: &str,
        ir: TemplateIr,
    ) -> Result<String, CompilerError> {
        match ir {
            TemplateIr::Dae => self.render_template_str_with_name(template, model_name),
            TemplateIr::Solve => {
                // Build the template context once per compilation, straight
                // from typed data: the previous path serialized the
                // scalarized DAE plus the lowered solve problem to JSON and
                // deserialized the problem back, per compilation - several
                // seconds of round-trip on large models with the actual
                // template rendering measured in milliseconds.
                if self.solve_template_renderer.get().is_none() {
                    let renderer = build_solve_template_renderer(&self.dae, true)?;
                    let _ = self.solve_template_renderer.set(renderer);
                }
                let renderer = self.solve_template_renderer.get().ok_or_else(|| {
                    CompilerError::TemplateError(CodegenError::template(
                        "solve template renderer was not initialized after build",
                    ))
                })?;
                renderer
                    .render_with_name(template, model_name)
                    .map_err(CompilerError::TemplateError)
            }
            TemplateIr::Flat => {
                render_flat_template_with_dae(&self.flat, &self.dae, template, model_name)
                    .map_err(CompilerError::TemplateError)
            }
            TemplateIr::Ast => {
                render_ast_template_with_name(self.resolved.inner(), template, model_name)
                    .map_err(CompilerError::TemplateError)
            }
        }
    }

    /// Render a Solve-view template with its artifacts and no DAE entry.
    pub fn render_solve_template_str_without_dae(
        &self,
        template: &str,
        model_name: &str,
    ) -> Result<String, CompilerError> {
        self.solve_renderer_without_dae()?
            .render_with_name(template, model_name)
            .map_err(CompilerError::TemplateError)
    }

    fn solve_renderer_without_dae(&self) -> Result<&SolveTemplateRenderer, CompilerError> {
        self.solve_template_renderer_without_dae
            .get_or_init(|| build_solve_template_renderer(&self.dae, false))
            .as_ref()
            .map_err(Clone::clone)
    }

    /// A Solve lowering refusal as a source diagnostic, located at the
    /// construct lowering refused, as the simulation path reports it.
    fn solve_lowering_error(
        &self,
        error: &(impl rumoca_core::PhaseError + std::fmt::Display),
    ) -> CompilerError {
        CompilerError::SourceDiagnosticsError {
            summary: format!("Solve lowering failed: {error}"),
            diagnostics: vec![error.to_diagnostic()],
            source_map: Box::new(self.source_map().clone()),
        }
    }

    pub fn to_ir_json(&self, ir: TemplateIr) -> Result<String, CompilerError> {
        match ir {
            TemplateIr::Dae => self.to_json(),
            TemplateIr::Solve => {
                let solve = lower_solve_problem(&self.dae)
                    .map_err(|err| self.solve_lowering_error(&err))?;
                serde_json::to_string_pretty(&solve)
                    .map_err(|err| CompilerError::JsonError(err.to_string()))
            }
            TemplateIr::Flat => serde_json::to_string_pretty(&self.flat)
                .map_err(|err| CompilerError::JsonError(err.to_string())),
            TemplateIr::Ast => serde_json::to_string_pretty(self.resolved.inner())
                .map_err(|err| CompilerError::JsonError(err.to_string())),
        }
    }

    /// Equation balance (equations - unknowns).
    pub fn balance(&self) -> i64 {
        self.balance_detail.balance()
    }

    /// Whether equation/unknown balance is exact.
    pub fn is_balanced(&self) -> bool {
        self.balance_detail.is_balanced()
    }

    /// Convert the DAE to JSON.
    pub fn to_json(&self) -> Result<String, CompilerError> {
        serde_json::to_string_pretty(&self.dae).map_err(|e| CompilerError::JsonError(e.to_string()))
    }
}

/// A high-level compiler for Modelica models.
///
/// This struct provides a builder-pattern interface for configuring and executing
/// the compilation pipeline from Modelica source code to DAE representation.
#[derive(Debug, Clone, Default)]
pub struct Compiler {
    /// The main model to compile.
    model_name: Option<String>,
    /// Additional source-root paths to load.
    source_root_paths: Vec<String>,
    /// Enable verbose output.
    verbose: bool,
    /// Keep every parameter guard of an equation as a run-time branch.
    retain_parameter_guards: bool,
    /// Put rumoca's embedded numerics packages on the model's path.
    numerics: bool,
}

#[cfg(feature = "scheduled-sim")]
pub(crate) struct DaeBatch(Session);

#[cfg(feature = "scheduled-sim")]
impl DaeBatch {
    pub(crate) fn compile(
        &mut self,
        model_name: &str,
    ) -> Result<DaeCompilationResult, CompilerError> {
        let result = compile_dae_model(&mut self.0, model_name)?;
        report_compile_warnings(&mut self.0, model_name);
        Ok(*result)
    }
}

fn compile_dae_model(
    session: &mut Session,
    model_name: &str,
) -> Result<Box<DaeCompilationResult>, CompilerError> {
    session
        .compile_model_dae_strict_reachable_uncached_with_recovery_detailed(model_name)
        .map_err(|failure| {
            strict_failure_error(*failure, |summary| CompilerError::CompileDiagnosticsError {
                summary,
                failures: Vec::new(),
                source_map: None,
            })
        })
}

impl Compiler {
    fn log_verbose(&self, message: impl AsRef<str>) {
        if self.verbose {
            eprintln!("{}", message.as_ref());
        }
    }

    /// Create a new compiler with default settings.
    pub fn new() -> Self {
        Self::default()
    }

    /// Set the main model to compile.
    pub fn model(mut self, name: &str) -> Self {
        self.model_name = Some(name.to_string());
        self
    }

    /// Keep an equation conditional whose guard reads a tunable parameter as a
    /// run-time branch also where its arms read different unknowns by value
    /// but differentiate the same ones; such an arm is otherwise selected at
    /// translation (SPEC_0040 DAE-C22).
    pub fn retain_parameter_guards(mut self, retain: bool) -> Self {
        self.retain_parameter_guards = retain;
        self
    }

    /// Put rumoca's embedded numerics packages (`Rumoca.*`) on the model's
    /// path. Off by default: a model reaches them only when asked for, or
    /// through a source root that provides `Rumoca`.
    pub fn numerics(mut self, numerics: bool) -> Self {
        self.numerics = numerics;
        self
    }

    fn session_config(&self) -> SessionConfig {
        SessionConfig {
            retain_parameter_guards: self.retain_parameter_guards,
            user_numerics: self.numerics,
            ..SessionConfig::default()
        }
    }

    /// Enable or disable verbose output.
    pub fn verbose(mut self, verbose: bool) -> Self {
        self.verbose = verbose;
        self
    }

    /// Add a source-root path to load before compiling.
    ///
    /// Source-root paths can be either:
    /// - A single .mo file
    /// - A directory containing .mo files
    pub fn source_root(mut self, path: &str) -> Self {
        self.source_root_paths.push(path.to_string());
        self
    }

    /// Add multiple source-root paths.
    pub fn source_roots(mut self, paths: &[String]) -> Self {
        self.source_root_paths.extend(paths.iter().cloned());
        self
    }

    /// Load a source-root path into the session.
    ///
    /// Handles both single files and directories recursively. The session
    /// records the root as loaded, so a later load plan of the same compile
    /// skips it and a root already in the session is not loaded again.
    fn load_source_root_into_session(
        &self,
        session: &mut Session,
        path: &str,
        mode: SourceRootLoadMode,
    ) -> Result<(), CompilerError> {
        let path_key = canonical_path_key(path);
        let expected_epoch = session.source_root_state_epoch();
        if !session.reserve_source_root_load(&path_key, expected_epoch) {
            return Ok(());
        }
        #[cfg(test)]
        SOURCE_ROOT_LOADS.with(|loads| loads.set(loads.get() + 1));
        let path_obj = Path::new(path);
        let parsed_source_root = match mode {
            SourceRootLoadMode::SelectedArtifacts => parse_source_root_for_selection(path_obj),
            _ => parse_source_root_with_cache(path_obj),
        }
        .map_err(|e| {
            session.cancel_source_root_load(&path_key, expected_epoch);
            if let Some(package_layout_error) = e.downcast_ref::<PackageLayoutError>() {
                return CompilerError::SourceDiagnosticsError {
                    summary: package_layout_error.to_string(),
                    diagnostics: package_layout_error.diagnostics().to_vec(),
                    source_map: Box::new(package_layout_error.source_map().clone()),
                };
            }
            CompilerError::ParseError(format!("{path}: {e:#}"))
        })?;

        let source_root_key = source_root_source_set_key(path);
        let applied = session.apply_parsed_source_root_if_current(
            &source_root_key,
            ParsedSourceRootLoad {
                source_root_kind: SourceRootKind::External,
                source_root_path: path_obj,
                cache_status: parsed_source_root.cache_status,
                path_key: &path_key,
                current_document_path: None,
                documents: parsed_source_root.documents,
                expected_epoch,
            },
        );
        // Nothing touches the session between the reservation and here, so the
        // load always applies; if it ever did not, the library would be missing
        // and every name in it would fail to resolve far from this cause.
        if applied.is_none() {
            return Err(CompilerError::ParseError(format!(
                "{path}: source root was not loaded because the session changed while it was parsed"
            )));
        }
        // One-shot strict compilation builds its plan from the loaded
        // documents. A root summary would build a second plan in isolation.
        if matches!(mode, SourceRootLoadMode::WithSemanticSummary) {
            let cache_dir = resolve_source_root_cache_dir();
            let _ = session.sync_source_root_semantic_summary_cache(
                &source_root_key,
                path_obj,
                cache_dir.as_deref(),
            );
        }

        if self.verbose
            && let Some(status) = session.source_root_status(&source_root_key)
        {
            eprintln!("{}", render_source_root_status_message(&status));
        }
        Ok(())
    }

    fn load_local_compile_unit(
        &self,
        session: &mut Session,
        source: &str,
        file_name: &str,
    ) -> Result<(), CompilerError> {
        let path = Path::new(file_name);
        if !path.is_file() {
            let _ = session.update_document(file_name, source);
            return Ok(());
        }
        // A file that a loaded source root already serves with this exact text
        // is compiled from that root's cached parse, the same as a model
        // referenced by name. Reading its enclosing package tree here would
        // re-parse the whole library as workspace documents.
        if let Some(uri) =
            loaded_source_root_document_uri(session, path, source, &self.source_root_paths)
        {
            self.log_verbose(format!(
                "[rumoca] Using loaded source-root document for {file_name}: {uri}"
            ));
            return Ok(());
        }

        for sibling in local_compile_unit_siblings(path)? {
            let sibling_path = sibling.to_string_lossy().to_string();
            // A sibling the user never referenced must not poison the
            // compile: skip unreadable files with a warning. If the model
            // actually needs the file, resolution reports the missing names.
            let sibling_source = match fs::read_to_string(&sibling) {
                Ok(sibling_source) => sibling_source,
                Err(error) => {
                    eprintln!(
                        "[rumoca] warning: skipping unreadable sibling source `{sibling_path}`: {error}"
                    );
                    continue;
                }
            };
            let _ = session.update_document(&sibling_path, &sibling_source);
        }

        let _ = session.update_document(file_name, source);
        Ok(())
    }

    /// Compile a Modelica file.
    pub fn compile_file(&self, path: &str) -> Result<CompilationResult, CompilerError> {
        let source =
            fs::read_to_string(path).map_err(|e| CompilerError::io_error(path, e.to_string()))?;

        self.compile_str(&source, path)
    }

    /// Parse a Modelica file into its syntax tree (SPEC_0007 Stage 1).
    ///
    /// The AST stage carries syntax, comments, and spans only, so this reads
    /// just the named file: no source root is loaded, no model is selected,
    /// and no name is resolved. The dump therefore stays available for a file
    /// whose referenced libraries are missing or fail to resolve.
    pub fn parse_file(&self, path: &str) -> Result<StoredDefinition, CompilerError> {
        let source =
            fs::read_to_string(path).map_err(|e| CompilerError::io_error(path, e.to_string()))?;

        self.parse_str(&source, path)
    }

    /// Compile a Modelica file through the flat-model stage only.
    pub fn compile_file_flat(&self, path: &str) -> Result<FlatModel, CompilerError> {
        let source =
            fs::read_to_string(path).map_err(|e| CompilerError::io_error(path, e.to_string()))?;

        self.compile_str_flat(&source, path)
    }

    /// Compile a Modelica file from a Path.
    pub fn compile_path(&self, path: &Path) -> Result<CompilationResult, CompilerError> {
        let path_str = path.to_string_lossy().to_string();
        self.compile_file(&path_str)
    }

    /// Compile a Modelica file through DAE only.
    ///
    /// This avoids retaining Flat and Resolved artifacts in callers that only
    /// need simulation-ready DAE output.
    pub fn compile_file_dae(&self, path: &str) -> Result<DaeCompilationResult, CompilerError> {
        let source =
            fs::read_to_string(path).map_err(|e| CompilerError::io_error(path, e.to_string()))?;

        self.compile_str_dae(&source, path)
    }

    /// Compile a Modelica file from a Path through DAE only.
    pub fn compile_path_dae(&self, path: &Path) -> Result<DaeCompilationResult, CompilerError> {
        let path_str = path.to_string_lossy().to_string();
        self.compile_file_dae(&path_str)
    }

    /// Compile Modelica source code.
    pub fn compile_str(
        &self,
        source: &str,
        file_name: &str,
    ) -> Result<CompilationResult, CompilerError> {
        let model_name = self
            .model_name
            .as_ref()
            .ok_or(CompilerError::NoModelSpecified)?;

        if self.verbose {
            eprintln!("[rumoca] Compiling model: {}", model_name);
            eprintln!("[rumoca] Source file: {}", file_name);
        }

        let strict_inputs = self.strict_source_inputs(source, file_name, model_name);
        if let Some(inputs) = &strict_inputs
            && let Some(compilation) = self.replay_strict_sources(
                inputs,
                model_name,
                Session::compile_from_source_selection,
            )
        {
            return Ok(self.finish_compilation(compilation));
        }

        let load_mode = SourceRootLoadMode::for_strict_compile(strict_inputs.is_some());
        let mut session = self.source_session(source, file_name, load_mode)?;

        if self.verbose {
            eprintln!(
                "[rumoca] Phase 3-6: Strict-reachable compile (with recovery diagnostics)..."
            );
        }

        let compilation = session
            .compile_model_strict_once(model_name)
            .map_err(|report| CompilerError::CompileDiagnosticsError {
                summary: report.failure_summary(usize::MAX),
                failures: report.failures,
                source_map: report.source_map.map(Box::new),
            })?;
        self.publish_strict_sources(
            strict_inputs.as_ref(),
            &mut session,
            source,
            file_name,
            model_name,
        );
        report_compile_warnings(&mut session, model_name);
        Ok(self.finish_compilation(compilation))
    }

    fn finish_compilation(&self, compilation: StrictCompilation) -> CompilationResult {
        let (result, resolved) = compilation.into_parts();
        if self.verbose {
            eprintln!("[rumoca] Compilation complete.");
            let counts = dae_counts(&result.dae);
            eprintln!("[rumoca]   States: {}", counts.states);
            eprintln!("[rumoca]   Algebraics: {}", counts.algebraics);
            eprintln!("[rumoca]   Parameters: {}", counts.parameters);
            eprintln!(
                "[rumoca]   Continuous equations (f_x): {}",
                counts.continuous_equations
            );
            eprintln!("[rumoca]   Balance: {}", result.balance_detail.balance());
        }

        CompilationResult::new(result.dae, result.balance_detail, result.flat, resolved)
    }

    /// Parse Modelica source code into its syntax tree (SPEC_0007 Stage 1).
    ///
    /// In-memory counterpart to [`Self::parse_file`]: the session stores the
    /// document exactly as a compile would (extension constructs expanded to
    /// standard Modelica), and a syntax error is reported with the parser's
    /// spans instead of a tree.
    pub fn parse_str(
        &self,
        source: &str,
        file_name: &str,
    ) -> Result<StoredDefinition, CompilerError> {
        if self.verbose {
            eprintln!("[rumoca] Parsing source: {}", file_name);
            eprintln!("[rumoca] Phase 1: Parsing (no source roots, no resolution)...");
        }

        let mut session = Session::new(self.session_config());
        let parse_error = session.update_document(file_name, source);
        if let Some(message) = parse_error {
            let Some((diagnostics, source_map)) =
                session.document_parse_diagnostics_with_source_map(file_name)
            else {
                return Err(CompilerError::ParseError(message));
            };
            return Err(CompilerError::SourceDiagnosticsError {
                summary: format!("failed to parse `{file_name}`"),
                diagnostics,
                source_map: Box::new(source_map),
            });
        }
        session
            .get_document(file_name)
            .and_then(|document| document.parsed().cloned())
            .ok_or_else(|| {
                CompilerError::ParseError(format!("no syntax tree stored for `{file_name}`"))
            })
    }

    /// Compile Modelica source code through the flat-model stage only.
    pub fn compile_str_flat(
        &self,
        source: &str,
        file_name: &str,
    ) -> Result<FlatModel, CompilerError> {
        let (mut session, model_name) = self.prepare_flat(source, file_name)?;
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery_detailed(model_name)
            .map_err(|failure| strict_failure_error(*failure, CompilerError::FlattenError))?;
        report_compile_warnings(&mut session, model_name);
        Ok(flat)
    }

    fn prepare_flat(
        &self,
        source: &str,
        file_name: &str,
    ) -> Result<(Session, &str), CompilerError> {
        let model_name = self
            .model_name
            .as_ref()
            .ok_or(CompilerError::NoModelSpecified)?;

        if self.verbose {
            eprintln!("[rumoca] Compiling model through Flat: {}", model_name);
            eprintln!("[rumoca] Source file: {}", file_name);
            eprintln!("[rumoca] Phase 1-5: Parsing, resolving, and flattening...");
        }

        let session =
            self.source_session(source, file_name, SourceRootLoadMode::WithSemanticSummary)?;
        Ok((session, model_name))
    }

    fn source_session(
        &self,
        source: &str,
        file_name: &str,
        load_mode: SourceRootLoadMode,
    ) -> Result<Session, CompilerError> {
        let mut session = Session::new(self.session_config());
        self.load_required_source_roots(&mut session, source, load_mode)?;

        if self.verbose {
            eprintln!("[rumoca] Phase 1-2: Parsing and resolving...");
        }
        self.load_local_compile_unit(&mut session, source, file_name)?;
        // A sibling file may be the only one referring to a source root.
        self.load_required_libraries(&mut session, source, load_mode)?;
        Ok(session)
    }

    #[cfg(feature = "scheduled-sim")]
    /// Share the source unit across targets. Each target gets its own strict reachability pass.
    pub(crate) fn dae_batch(
        &self,
        source: &str,
        file_name: &str,
    ) -> Result<DaeBatch, CompilerError> {
        self.source_session(source, file_name, SourceRootLoadMode::ParsedDocuments)
            .map(DaeBatch)
    }

    /// Compile Modelica source code through DAE only.
    pub fn compile_str_dae(
        &self,
        source: &str,
        file_name: &str,
    ) -> Result<DaeCompilationResult, CompilerError> {
        let model_name = self
            .model_name
            .as_ref()
            .ok_or(CompilerError::NoModelSpecified)?;

        if self.verbose {
            eprintln!("[rumoca] Compiling model through DAE: {}", model_name);
            eprintln!("[rumoca] Source file: {}", file_name);
        }

        let strict_inputs = self.strict_source_inputs(source, file_name, model_name);
        if let Some(inputs) = &strict_inputs
            && let Some(result) = self.replay_strict_sources(
                inputs,
                model_name,
                Session::compile_dae_from_source_selection,
            )
        {
            self.report_dae_compilation_complete(&result);
            return Ok(*result);
        }

        let load_mode = SourceRootLoadMode::for_strict_compile(strict_inputs.is_some());
        let mut session = self.source_session(source, file_name, load_mode)?;

        if self.verbose {
            eprintln!("[rumoca] Phase 3-6: Strict-reachable DAE compile...");
        }

        let result = compile_dae_model(&mut session, model_name)?;

        self.publish_strict_sources(
            strict_inputs.as_ref(),
            &mut session,
            source,
            file_name,
            model_name,
        );
        report_compile_warnings(&mut session, model_name);
        self.report_dae_compilation_complete(&result);
        Ok(*result)
    }

    fn report_dae_compilation_complete(&self, result: &DaeCompilationResult) {
        if self.verbose {
            eprintln!("[rumoca] DAE compilation complete.");
            let counts = dae_counts(&result.dae);
            eprintln!("[rumoca]   States: {}", counts.states);
            eprintln!("[rumoca]   Algebraics: {}", counts.algebraics);
            eprintln!("[rumoca]   Parameters: {}", counts.parameters);
            eprintln!(
                "[rumoca]   Continuous equations (f_x): {}",
                counts.continuous_equations
            );
            eprintln!("[rumoca]   Balance: {}", result.balance_detail.balance());
        }
    }
}

/// Return the URI of the loaded source-root document that serves `path`, when
/// that document was read from the same file and `source` is exactly the
/// file's current text.
///
/// Source-root documents are keyed by the source-root path joined with the
/// file's path relative to that root, so the lookup maps the canonical file
/// path back into each root's own spelling. A root that was not loaded has no
/// backed documents and never matches.
fn loaded_source_root_document_uri(
    session: &Session,
    path: &Path,
    source: &str,
    source_root_paths: &[String],
) -> Option<String> {
    let canonical_file = path.canonicalize().ok()?;
    let uri = source_root_paths.iter().find_map(|root| {
        let root_path = Path::new(root);
        let relative = canonical_file
            .strip_prefix(root_path.canonicalize().ok()?)
            .ok()?;
        let uri = if relative.as_os_str().is_empty() {
            root.clone()
        } else {
            root_path.join(relative).to_string_lossy().to_string()
        };
        session.is_source_root_backed_document(&uri).then_some(uri)
    })?;
    let file_text = fs::read_to_string(&canonical_file).ok()?;
    (file_text == source).then_some(uri)
}

/// The error for a failed strict compile, rendered as it was raised: a failure
/// that carries structured diagnostics (code, labels, and their source map) is
/// the typed compile diagnostic, so every path renders the same failure alike;
/// one with only a summary goes to `plain`.
fn strict_failure_error(
    failure: StrictCompileFailure,
    plain: impl FnOnce(String) -> CompilerError,
) -> CompilerError {
    if failure.failures.is_empty() {
        return plain(failure.summary);
    }
    CompilerError::CompileDiagnosticsError {
        summary: failure.summary,
        failures: failure.failures,
        source_map: Some(failure.source_map),
    }
}

/// Print every warning-severity diagnostic the compiled model carries.
///
/// A compile that succeeds still has things the language requires a tool to
/// say: MLS 3.7 §12.3 deprecates an external function that declares no
/// purity, and MLS 3.6 §12.3 stated the report as a requirement. Those
/// diagnostics exist in the session, but until they are printed the only
/// consumers are the editor and the API, so a `rumoca compile` run reports
/// nothing and the deprecation reaches nobody. Warnings never change the exit
/// status: they are reports, not rejections.
///
/// The report is the model's target-scoped (save) diagnostics: they read the
/// strict target resolution the compile retained, so reporting resolves
/// nothing again and covers exactly the classes the model reaches. The body and
/// model-stage warnings (synthesized inners and WD001 structural selections)
/// come from the successful strict full or DAE compilation. The strict Flat
/// compile only retains the resolved input, so reporting can request later
/// stages there.
fn report_compile_warnings(session: &mut Session, model_name: &str) {
    let diagnostics = session.semantic_diagnostics_query(model_name, SemanticDiagnosticsMode::Save);
    let source_map = diagnostics.source_map;
    for diagnostic in diagnostics
        .diagnostics
        .iter()
        .filter(|diagnostic| matches!(diagnostic.severity, DiagnosticSeverity::Warning))
    {
        let code = diagnostic.code.as_deref().unwrap_or("warning");
        match source_map
            .as_ref()
            .zip(diagnostic.labels.first())
            .and_then(|(map, label)| rumoca_compile::compile::source_span_location(map, label.span))
        {
            // `TextPosition` is the editor-protocol form: zero-based line and
            // zero-based UTF-16 column. A terminal `file:line:col` is one-based
            // everywhere else this compiler prints one, so both fields are
            // shifted here rather than reported in an editor's coordinates.
            Some(location) => eprintln!(
                "[rumoca] warning[{code}]: {} ({}:{}:{})",
                diagnostic.message,
                location.file_name,
                location.start.line + 1,
                location.start.character + 1
            ),
            None => eprintln!("[rumoca] warning[{code}]: {}", diagnostic.message),
        }
    }
}

#[cfg(test)]
mod tests;

// Source roots this test thread has loaded into a session (tests run one per
// thread), so a test can see how many times a compile loads each root.
#[cfg(test)]
thread_local! {
    static SOURCE_ROOT_LOADS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
fn take_source_root_loads() -> usize {
    SOURCE_ROOT_LOADS.with(|loads| loads.replace(0))
}

#[cfg(test)]
mod source_root_tests;
