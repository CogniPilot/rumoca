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
    PackageLayoutError, canonical_path_key, parse_source_root_with_cache,
    render_source_root_status_message, resolve_source_root_cache_dir, source_root_source_set_key,
};
use rumoca_core::DiagnosticSeverity;
use rumoca_phase_resolve::ResolvedTree;
use rumoca_sim::{lower_solve_package, lower_solve_problem};

use crate::error::CompilerError;

mod libraries;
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

    pub fn to_ir_json(&self, ir: TemplateIr) -> Result<String, CompilerError> {
        match ir {
            TemplateIr::Dae => self.to_json(),
            TemplateIr::Solve => {
                let solve = lower_solve_problem(&self.dae)
                    .map_err(|err| CompilerError::JsonError(err.to_string()))?;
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
        let parsed_source_root = parse_source_root_with_cache(path_obj).map_err(|e| {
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

    /// The qualified names of the classes that declare an `experiment`
    /// annotation, from `path` and the source roots it loads: the models a
    /// library means to be run as they stand. With a model set, only that
    /// class and the classes nested in it are listed. Nothing is compiled.
    pub fn experiment_models_file(&self, path: &str) -> Result<Vec<String>, CompilerError> {
        let source =
            fs::read_to_string(path).map_err(|e| CompilerError::io_error(path, e.to_string()))?;
        let mut session = Session::new(self.session_config());
        let load_mode = SourceRootLoadMode::ParsedDocuments;
        self.load_required_source_roots(&mut session, &source, load_mode)?;
        self.load_local_compile_unit(&mut session, &source, path)?;
        self.load_required_libraries(&mut session, &source, load_mode)?;
        let names = session
            .experiment_class_names()
            .map_err(|e| CompilerError::ResolveError(format!("{e:#}")))?;
        Ok(match &self.model_name {
            Some(scope) => names
                .into_iter()
                .filter(|name| {
                    name == scope
                        || name
                            .strip_prefix(scope.as_str())
                            .is_some_and(|rest| rest.starts_with('.'))
                })
                .collect(),
            None => names,
        })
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

        let mut session = Session::new(self.session_config());
        let load_mode = SourceRootLoadMode::ParsedDocuments;
        self.load_required_source_roots(&mut session, source, load_mode)?;

        if self.verbose {
            eprintln!("[rumoca] Phase 1-2: Parsing and resolving...");
        }
        self.load_local_compile_unit(&mut session, source, file_name)?;
        // A sibling file may be the only one referring to a source root.
        self.load_required_libraries(&mut session, source, load_mode)?;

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
        let model_name = self
            .model_name
            .as_ref()
            .ok_or(CompilerError::NoModelSpecified)?;

        if self.verbose {
            eprintln!("[rumoca] Compiling model through Flat: {}", model_name);
            eprintln!("[rumoca] Source file: {}", file_name);
            eprintln!("[rumoca] Phase 1-5: Parsing, resolving, and flattening...");
        }

        let mut session = Session::new(self.session_config());
        let load_mode = SourceRootLoadMode::WithSemanticSummary;
        self.load_required_source_roots(&mut session, source, load_mode)?;
        self.load_local_compile_unit(&mut session, source, file_name)?;
        // A sibling file may be the only one referring to a source root.
        self.load_required_libraries(&mut session, source, load_mode)?;
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery_detailed(model_name)
            .map_err(|failure| strict_failure_error(*failure, CompilerError::FlattenError))?;
        report_compile_warnings(&mut session, model_name);
        Ok(flat)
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

        let mut session = Session::new(self.session_config());
        let load_mode = SourceRootLoadMode::ParsedDocuments;
        self.load_required_source_roots(&mut session, source, load_mode)?;

        if self.verbose {
            eprintln!("[rumoca] Phase 1-2: Parsing and resolving...");
        }
        self.load_local_compile_unit(&mut session, source, file_name)?;
        // A sibling file may be the only one referring to a source root.
        self.load_required_libraries(&mut session, source, load_mode)?;

        if self.verbose {
            eprintln!("[rumoca] Phase 3-6: Strict-reachable DAE compile...");
        }

        let result = session
            .compile_model_dae_strict_reachable_uncached_with_recovery_detailed(model_name)
            .map_err(|failure| {
                strict_failure_error(*failure, |summary| CompilerError::CompileDiagnosticsError {
                    summary,
                    failures: Vec::new(),
                    source_map: None,
                })
            })?;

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
mod tests {
    use super::*;
    use tempfile::tempdir;

    #[test]
    fn test_simple_model() {
        let source = r#"
            model Test
                Real x(start=0);
            equation
                der(x) = 1;
            end Test;
        "#;

        let result = Compiler::new().model("Test").compile_str(source, "test.mo");

        assert!(result.is_ok(), "Compilation failed: {:?}", result.err());
        let result = result.unwrap();
        assert_eq!(
            result.dae.inspect(|view| {
                view.variables()
                    .filter(|(_, variable)| variable.role() == VariableRole::State)
                    .count()
            }),
            1
        );
    }

    #[test]
    fn test_dae_only_compile_returns_dae_without_full_artifacts() {
        let source = r#"
            model Test
                Real x(start=0);
            equation
                der(x) = 1;
            end Test;
        "#;

        let result = Compiler::new()
            .model("Test")
            .compile_str_dae(source, "test.mo")
            .expect("DAE-only compile should succeed");

        assert_eq!(
            result.dae.inspect(|view| {
                view.variables()
                    .filter(|(_, variable)| variable.role() == VariableRole::State)
                    .count()
            }),
            1
        );
        assert_eq!(result.balance_detail.state_unknowns, 1);
    }

    #[test]
    fn test_dae_only_compile_preserves_structured_parse_diagnostics() {
        let err = Compiler::new()
            .model("Broken")
            .compile_str_dae("model Broken\n  Real x\nend Broken;\n", "Broken.mo")
            .expect_err("broken active document must fail DAE-only strict compile");

        match err {
            CompilerError::CompileDiagnosticsError {
                failures,
                source_map,
                ..
            } => {
                assert!(
                    source_map.is_some(),
                    "DAE-only compile must preserve the source map for CLI diagnostics"
                );
                assert!(
                    failures
                        .iter()
                        .any(|failure| failure.error_code.as_deref() == Some("EP001")
                            && failure.primary_label().is_some()),
                    "DAE-only compile must preserve structured parse failures: {failures:?}"
                );
            }
            other => panic!("expected structured compile diagnostics, got {other:?}"),
        }
    }

    #[test]
    fn test_typecheck_failure_carries_spanned_diagnostics_to_the_cli() {
        // Phase failures must reach the CLI as structured diagnostics with
        // the error's real source label, not a stringified summary anchored
        // at the class header ("phase failed").
        let source = r#"
            model BadDim
                constant Integer n = -1;
                Real x[n];
            equation
                der(x[1]) = 1;
            end BadDim;
        "#;

        let err = Compiler::new()
            .model("BadDim")
            .compile_str(source, "BadDim.mo")
            .expect_err("unevaluable dimensions must fail typecheck");

        match err {
            CompilerError::CompileDiagnosticsError {
                failures,
                source_map,
                ..
            } => {
                assert!(source_map.is_some(), "source map required for rendering");
                let failure = failures
                    .iter()
                    .find(|failure| failure.error_code.as_deref() == Some("ET004"))
                    .unwrap_or_else(|| panic!("expected an ET004 failure: {failures:?}"));
                let label = failure
                    .primary_label()
                    .expect("typecheck failure must carry its own source label");
                assert_ne!(
                    label.message.as_deref(),
                    Some("phase failed"),
                    "label must be the diagnostic's own span, not the class-header fallback"
                );
            }
            other => panic!("expected structured compile diagnostics, got {other:?}"),
        }
    }

    #[test]
    fn test_resolve_failure_does_not_cascade_into_later_phases() {
        // One user error must produce one diagnostic: an unresolved reference
        // is reported by resolve (ER002) and must not be re-reported by
        // flatten/ToDae (ED008 etc.) after the pipeline runs on anyway.
        let source = r#"
            model Cascade
                Real x;
            equation
                x = y + 1;
            end Cascade;
        "#;

        let err = Compiler::new()
            .model("Cascade")
            .compile_str(source, "Cascade.mo")
            .expect_err("unresolved reference must fail compile");

        match err {
            CompilerError::CompileDiagnosticsError { failures, .. } => {
                assert!(
                    failures
                        .iter()
                        .any(|failure| failure.error_code.as_deref() == Some("ER002")),
                    "resolve failure must be reported: {failures:?}"
                );
                assert!(
                    failures.iter().all(|failure| failure.phase.is_none()),
                    "no later phase may run (and re-report) after a resolve \
                     failure in the target's files: {failures:?}"
                );
            }
            other => panic!("expected structured compile diagnostics, got {other:?}"),
        }
    }

    #[test]
    fn test_compile_file_tolerates_path_spelling_variants() {
        // The directory scan yields the requested file under its own
        // spelling; a different but equivalent argument spelling (`./`
        // segment, bare relative name) must not register the file twice and
        // report EM001 "duplicate class" against itself.
        let temp = tempdir().expect("tempdir");
        let solo = temp.path().join("Solo.mo");
        fs::write(
            &solo,
            r#"
            model Solo
                Real x(start=0, fixed=true);
            equation
                der(x) = 1;
            end Solo;
            "#,
        )
        .expect("write solo");

        let dotted = format!("{}/./Solo.mo", temp.path().display());
        let result = Compiler::new().model("Solo").compile_file(&dotted);
        assert!(
            result.is_ok(),
            "equivalent path spelling must not self-duplicate: {:?}",
            result.err()
        );
    }

    #[test]
    fn test_compile_file_skips_unreadable_sibling_sources() {
        // A non-UTF-8 sibling the user never referenced must not poison the
        // compile of an unrelated file in the same directory.
        let temp = tempdir().expect("tempdir");
        let solo = temp.path().join("Solo.mo");
        fs::write(
            &solo,
            r#"
            model Solo
                Real x(start=0, fixed=true);
            equation
                der(x) = 1;
            end Solo;
            "#,
        )
        .expect("write solo");
        fs::write(temp.path().join("junk.mo"), [0xff, 0xfe, 0xff]).expect("write junk");

        let result = Compiler::new()
            .model("Solo")
            .compile_file(&solo.to_string_lossy());
        assert!(
            result.is_ok(),
            "unreadable sibling must be skipped, not fatal: {:?}",
            result.err()
        );
    }

    #[test]
    fn test_compile_file_loads_same_directory_siblings() {
        let temp = tempdir().expect("tempdir");
        let helper = temp.path().join("Helper.mo");
        let root = temp.path().join("Root.mo");
        fs::write(
            &helper,
            r#"
            model Helper
                Real x(start=0);
            equation
                der(x) = 1;
            end Helper;
            "#,
        )
        .expect("write helper");
        fs::write(
            &root,
            r#"
            model Root
                Helper h;
            end Root;
            "#,
        )
        .expect("write root");

        let result = Compiler::new()
            .model("Root")
            .compile_file(&root.to_string_lossy());

        assert!(
            result.is_ok(),
            "sibling files in the same directory must be part of the compile unit: {:?}",
            result.err()
        );
    }

    #[test]
    fn test_compile_file_ignores_unrelated_sibling_parse_error() {
        let temp = tempdir().expect("tempdir");
        let helper = temp.path().join("Helper.mo");
        let broken = temp.path().join("Broken.mo");
        let root = temp.path().join("Root.mo");
        fs::write(
            &helper,
            r#"
            model Helper
                Real x(start=0);
            equation
                der(x) = 1;
            end Helper;
            "#,
        )
        .expect("write helper");
        fs::write(&broken, "model Broken\n  Real x\nend Broken;\n").expect("write broken");
        fs::write(
            &root,
            r#"
            model Root
                Helper h;
            end Root;
            "#,
        )
        .expect("write root");

        let result = Compiler::new()
            .model("Root")
            .compile_file(&root.to_string_lossy())
            .expect("strict target compile must ignore unrelated sibling parse errors");
        let index = rumoca_ir_ast::ClassDefIndex::from_tree(result.resolved.inner());
        assert!(
            index.get_by_qualified_name("Root").is_some(),
            "the compilation must carry the requested model's Resolve proof"
        );
        assert!(
            index.get_by_qualified_name("Helper").is_some(),
            "the Resolve proof must contain the requested dependency"
        );
        assert!(
            index.get_by_qualified_name("Broken").is_none(),
            "the Resolve proof must be the exact target closure, not the recovered global plan"
        );
    }

    #[test]
    fn test_compile_file_reports_required_sibling_parse_error() {
        let temp = tempdir().expect("tempdir");
        let helper = temp.path().join("Helper.mo");
        let root = temp.path().join("Root.mo");
        fs::write(&helper, "model Helper\n  Real x\nend Helper;\n").expect("write helper");
        fs::write(
            &root,
            r#"
            model Root
                Helper h;
            end Root;
            "#,
        )
        .expect("write root");

        let err = Compiler::new()
            .model("Root")
            .compile_file(&root.to_string_lossy())
            .expect_err("required broken sibling must fail strict compile");
        let message = err.to_string();
        // The compile unit is collected under canonical paths, so the error
        // names the helper in canonical spelling; a raw tempdir spelling can
        // differ (Windows 8.3 short names, macOS /tmp symlink).
        let helper_canonical = helper.canonicalize().expect("canonicalize helper");
        assert!(
            message.contains(&helper_canonical.to_string_lossy().to_string()),
            "original helper parse error should be surfaced: {message}"
        );
        assert!(
            !message.contains("unresolved type reference"),
            "required broken sibling must not degrade into unresolved type errors: {message}"
        );
    }

    #[test]
    fn test_compile_file_reports_active_parse_error_via_compile_diagnostics() {
        let temp = tempdir().expect("tempdir");
        let broken = temp.path().join("Broken.mo");
        fs::write(&broken, "model Broken\n  Real x\nend Broken;\n").expect("write broken");

        let err = Compiler::new()
            .model("Broken")
            .compile_file(&broken.to_string_lossy())
            .expect_err("broken active document must fail strict compile");
        match err {
            CompilerError::CompileDiagnosticsError { failures, .. } => {
                assert!(
                    failures
                        .iter()
                        .any(|failure| failure.error_code.as_deref() == Some("EP001")),
                    "active parse errors must surface as structured parse diagnostics: {failures:?}"
                );
            }
            other => panic!("expected structured compile diagnostics, got {other:?}"),
        }
    }

    #[test]
    fn test_compile_file_loads_enclosing_package_tree() {
        let temp = tempdir().expect("tempdir");
        let pkg = temp.path().join("Pkg");
        let sub = pkg.join("Sub");
        fs::create_dir_all(&sub).expect("mkdir");
        fs::write(pkg.join("package.mo"), "package Pkg end Pkg;").expect("write package");
        fs::write(sub.join("package.mo"), "within Pkg; package Sub end Sub;")
            .expect("write sub package");
        fs::write(
            sub.join("Helper.mo"),
            r#"
            within Pkg.Sub;
            model Helper
                Real x(start=0);
            equation
                der(x) = 1;
            end Helper;
            "#,
        )
        .expect("write helper");
        let root = sub.join("Root.mo");
        fs::write(
            &root,
            r#"
            within Pkg.Sub;
            model Root
                Helper h;
            end Root;
            "#,
        )
        .expect("write root");
        fs::write(
            temp.path().join("Unrelated.mo"),
            "model Unrelated end Unrelated;",
        )
        .expect("write unrelated");

        let result = Compiler::new()
            .model("Pkg.Sub.Root")
            .compile_file(&root.to_string_lossy());

        assert!(
            result.is_ok(),
            "compile unit must include the enclosing package tree without unrelated parents: {:?}",
            result.err()
        );
    }

    /// Write a source root holding `Pkg` with a model, its dependency, and an
    /// unrelated function whose missing purity prefix is a warning.
    fn write_source_root_library(root: &Path) -> std::path::PathBuf {
        let sub = root.join("Pkg").join("Sub");
        fs::create_dir_all(&sub).expect("mkdir");
        fs::write(root.join("Pkg").join("package.mo"), "package Pkg end Pkg;")
            .expect("write package");
        fs::write(sub.join("package.mo"), "within Pkg; package Sub end Sub;")
            .expect("write sub package");
        fs::write(
            root.join("Pkg").join("Ext.mo"),
            "within Pkg;\nfunction Ext\n  input Real x;\n  output Real y;\n  external \"C\" y = ext(x);\nend Ext;\n",
        )
        .expect("write unrelated function");
        fs::write(
            sub.join("Helper.mo"),
            "within Pkg.Sub;\nmodel Helper\n  Real x(start=0);\nequation\n  der(x) = 1;\nend Helper;\n",
        )
        .expect("write helper");
        let model = sub.join("Root.mo");
        fs::write(
            &model,
            "within Pkg.Sub;\nmodel Root\n  Helper h;\n  Real y;\nequation\n  y = 2*h.x;\nend Root;\n",
        )
        .expect("write root");
        model
    }

    fn loaded_session(compiler: &Compiler, source: &str, file_name: &str) -> Session {
        let mut session = Session::new(compiler.session_config());
        compiler
            .load_required_source_roots(
                &mut session,
                source,
                SourceRootLoadMode::WithSemanticSummary,
            )
            .expect("load source roots");
        compiler
            .load_local_compile_unit(&mut session, source, file_name)
            .expect("load compile unit");
        session
    }

    /// SPEC_0040 DAE-C22: only a parameter guard over structurally different
    /// branches is selected at translation, and it is reported once, at its
    /// equation, naming the parameter that can no longer be set.
    #[test]
    fn a_structural_parameter_selection_is_reported_at_its_equation() {
        let source = "model GuardKinds\n  parameter Boolean on = true;\n  \
                      parameter Boolean useB = true;\n  Real x(start = 1, fixed = true);\n  \
                      Real b;\n  Real y;\n  Real z;\nequation\n  der(x) = -x;\n  b = 2 * x;\n  \
                      y = if on then x else 3 * x;\n  z = if useB then x else b;\nend GuardKinds;\n";
        let compiler = Compiler::new().model("GuardKinds");
        let mut session = loaded_session(&compiler, source, "GuardKinds.mo");
        let warnings = rendered_warnings(&mut session, "GuardKinds")
            .into_iter()
            .filter(|warning| warning.contains("WD001"))
            .collect::<Vec<_>>();
        assert_eq!(warnings.len(), 1, "{warnings:?}");
        // The label is the `z = if useB ...` equation: zero-based line 11.
        assert!(
            warnings[0].contains("parameter useB cannot be set")
                && warnings[0].contains("GuardKinds.mo:11"),
            "{warnings:?}"
        );
    }

    /// `retain_parameter_guards` keeps a parameter-guarded if-equation whose
    /// arms read different unknowns by value as a run-time conditional, with
    /// no WD001, which SPEC_0040 DAE-C22 would select at translation; arms
    /// that differentiate different unknowns are still selected.
    #[test]
    fn retained_parameter_guards_keep_arms_with_the_same_derivatives() {
        let compile = |arms: &str, retain: bool| {
            let source = format!(
                "model Conv\n  parameter Boolean conv = false;\n  \
                 Real q(start = 1, fixed = true);\n  Real a;\nequation\n  \
                 der(q) = -a;\n  if conv then\n    {arms}\n  end if;\nend Conv;\n"
            );
            let compiler = Compiler::new()
                .model("Conv")
                .retain_parameter_guards(retain);
            let mut session = loaded_session(&compiler, &source, "Conv.mo");
            let wd001 = rendered_warnings(&mut session, "Conv")
                .iter()
                .filter(|warning| warning.contains("WD001"))
                .count();
            let conditionals = compiler
                .compile_str(&source, "Conv.mo")
                .expect("compile")
                .to_json()
                .expect("DAE JSON")
                .matches("\"conditional\"")
                .count();
            (conditionals, wd001)
        };
        let by_value = "a = q^2;\n  else\n    a = 0;";
        assert_eq!(compile(by_value, false), (0, 1));
        assert_eq!(compile(by_value, true), (1, 0));
        let by_derivative = "der(a) = -q;\n  else\n    a = q - 1;";
        assert_eq!(compile(by_derivative, true), (0, 1));
    }

    /// SPEC_0040 DAE-C22: a call argument a declared output dimension of the
    /// callee reads fixes the result shape at translation, so it is reported
    /// once, at the call, naming the parameter that can no longer be set.
    #[test]
    fn a_keyed_function_argument_parameter_is_reported_at_its_call() {
        let source = "function ramp\n  input Integer n;\n  output Real y[n];\nalgorithm\n  \
                      y := zeros(n);\n  for i in 1:n loop\n    y[i] := i;\n  end for;\nend ramp;\n\
                      model Keyed\n  parameter Integer n = 3;\n  Real y;\nequation\n  \
                      y = sum(ramp(n));\nend Keyed;\n";
        let compiler = Compiler::new().model("Keyed");
        let mut session = loaded_session(&compiler, source, "Keyed.mo");
        let warnings = rendered_warnings(&mut session, "Keyed")
            .into_iter()
            .filter(|warning| warning.contains("WD001"))
            .collect::<Vec<_>>();
        assert_eq!(warnings.len(), 1, "{warnings:?}");
        // The label is the `ramp(n)` call: zero-based line 13.
        assert!(
            warnings[0].contains("parameter n cannot be set")
                && warnings[0].contains("Keyed.mo:13"),
            "{warnings:?}"
        );
    }

    fn rendered_warnings(session: &mut Session, model_name: &str) -> Vec<String> {
        let diagnostics = session.compile_model_diagnostics(model_name);
        let source_map = diagnostics.source_map;
        diagnostics
            .diagnostics
            .iter()
            .map(|diagnostic| {
                let location = source_map
                    .as_ref()
                    .zip(diagnostic.labels.first())
                    .and_then(|(map, label)| {
                        rumoca_compile::compile::source_span_location(map, label.span)
                    })
                    .map(|loc| format!("{}:{}", loc.file_name, loc.start.line));
                format!(
                    "{:?} {:?} {} {:?}",
                    diagnostic.severity, diagnostic.code, diagnostic.message, location
                )
            })
            .collect()
    }

    #[test]
    fn test_model_file_inside_loaded_source_root_reuses_source_root_documents() {
        let temp = tempdir().expect("tempdir");
        let root = temp.path().join("lib");
        let model_file = write_source_root_library(&root);
        let model_name = "Pkg.Sub.Root";
        let by_name_source = format!("model Probe\n  {model_name} r;\nend Probe;\n");
        let probe_file = root.join("Probe.mo");
        fs::write(&probe_file, &by_name_source).expect("write probe");
        let probe_name = probe_file.to_string_lossy().to_string();
        let root_str = root.to_string_lossy().to_string();
        let compiler = Compiler::new().model(model_name).source_root(&root_str);

        let file_source = fs::read_to_string(&model_file).expect("read model");
        let file_name = model_file.to_string_lossy().to_string();
        let mut by_file = loaded_session(&compiler, &file_source, &file_name);
        let mut by_name = loaded_session(&compiler, &by_name_source, &probe_name);
        assert_eq!(by_file.document_uris(), by_name.document_uris());
        assert_eq!(by_file.document_uris().len(), 6);

        // Every library file stays the source root's parsed document with no
        // live text overlay: none was re-read and re-parsed as a workspace
        // document of the compile unit.
        for file in [
            "Pkg/package.mo",
            "Pkg/Ext.mo",
            "Pkg/Sub/package.mo",
            "Pkg/Sub/Helper.mo",
            "Pkg/Sub/Root.mo",
            "Probe.mo",
        ] {
            // Documents are keyed by the path the source-root walk produced
            // under the root as given: native separators, no canonicalization
            // (a canonical key differs on macOS, where the temporary root is a
            // symlink, and on Windows, where it carries the verbatim prefix).
            let uri = file
                .split('/')
                .fold(root.clone(), |path, component| path.join(component))
                .to_string_lossy()
                .to_string();
            assert_eq!(
                by_file
                    .get_document(&uri)
                    .expect("library document")
                    .parsed(),
                by_name
                    .get_document(&uri)
                    .expect("library document")
                    .parsed()
            );
            for session in [&by_file, &by_name] {
                assert!(
                    session.is_source_root_backed_document(&uri),
                    "{uri} must remain a source-root document"
                );
                let document = session.get_document(&uri).expect("library document");
                assert!(
                    document.content.is_empty(),
                    "{uri} must not be re-parsed as a workspace document"
                );
                assert_eq!(
                    session.document_source_text(&uri).expect("source").as_ref(),
                    fs::read_to_string(&uri).expect("read source")
                );
            }
        }

        assert_eq!(
            rendered_warnings(&mut by_file, model_name),
            rendered_warnings(&mut by_name, model_name),
            "a model file inside a loaded source root reports the by-name diagnostics"
        );

        // SPEC_0001: declaration ids belong to a compilation unit. Both paths
        // use the same source inventory, so the complete storage must match.
        let dae_storage = |json: String| {
            let value: serde_json::Value = serde_json::from_str(&json).expect("DAE JSON");
            value["storage"].clone()
        };
        let from_file = compiler
            .compile_file(&file_name)
            .expect("compile model file")
            .to_json()
            .expect("json");
        let from_name = compiler
            .compile_str(&by_name_source, &probe_name)
            .expect("compile by name")
            .to_json()
            .expect("json");
        assert_eq!(dae_storage(from_file), dae_storage(from_name));
    }

    #[test]
    fn test_edited_model_file_inside_source_root_compiles_the_given_text() {
        let temp = tempdir().expect("tempdir");
        let root = temp.path().join("lib");
        let model_file = write_source_root_library(&root);
        let compiler = Compiler::new()
            .model("Pkg.Sub.Root")
            .source_root(&root.to_string_lossy());
        let edited = fs::read_to_string(&model_file)
            .expect("read model")
            .replace("y = 2*h.x;", "y = 7*h.x;");
        let file_name = model_file.to_string_lossy().to_string();

        let session = loaded_session(&compiler, &edited, &file_name);
        let document = session.get_document(&file_name).expect("model document");
        assert_eq!(
            document.content.as_ref(),
            edited,
            "text that differs from the file must be compiled as given"
        );
        let json = compiler
            .compile_str(&edited, &file_name)
            .expect("compile edited text")
            .to_json()
            .expect("json");
        assert!(
            json.contains("\"integer\": 7"),
            "edited equation must reach the DAE: {json}"
        );
    }

    #[test]
    fn test_no_model_specified() {
        let source = "model Test end Test;";
        let result = Compiler::new().compile_str(source, "test.mo");
        assert!(matches!(result, Err(CompilerError::NoModelSpecified)));
    }

    #[test]
    fn test_to_json() {
        let source = r#"
            model Test
                Real x(start=0);
            equation
                der(x) = 1;
            end Test;
        "#;

        let result = Compiler::new()
            .model("Test")
            .compile_str(source, "test.mo")
            .unwrap();

        let json = result.to_json();
        assert!(json.is_ok());
        let value: serde_json::Value = serde_json::from_str(&json.unwrap()).unwrap();
        let obj = value.as_object().expect("DAE JSON should be an object");
        assert_eq!(
            obj.get("schema_version")
                .and_then(serde_json::Value::as_u64),
            Some(u64::from(rumoca_ir_dae::DAE_SCHEMA_VERSION))
        );
        assert!(obj.contains_key("source_map"));
        let storage = obj
            .get("storage")
            .and_then(serde_json::Value::as_object)
            .expect("wire-v11 DAE must contain private storage records");
        assert_eq!(
            storage
                .get("variables")
                .and_then(serde_json::Value::as_array)
                .map(Vec::len),
            Some(1)
        );
        assert!(
            storage
                .get("continuous_equation_operations")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|operations| {
                    operations.len() == 1 && operations[0].get("residual").is_some()
                }),
            "checked continuous ownership must survive the wire projection"
        );
        assert!(
            storage
                .get("expressions")
                .and_then(|expressions| expressions.get("provenance"))
                .and_then(serde_json::Value::as_array)
                .is_some_and(|provenance| !provenance.is_empty()),
            "every checked expression must retain provenance in wire-v11"
        );
        assert!(!obj.contains_key("x"));
        assert!(!obj.contains_key("f_x"));
    }

    #[test]
    fn test_to_json_hybrid_includes_runtime_partitions() {
        let source = r#"
            model Hybrid
                parameter Real k = 1;
                Real x(start=0);
                discrete Real zr(start=0);
                discrete Integer mi(start=0);
            initial equation
                x = 0;
            equation
                der(x) = k;
                when x > 0.5 then
                    zr = pre(zr) + 1;
                    mi = pre(mi) + 1;
                end when;
            end Hybrid;
        "#;

        let result = Compiler::new()
            .model("Hybrid")
            .compile_str(source, "hybrid.mo")
            .unwrap();

        let value: serde_json::Value = serde_json::from_str(&result.to_json().unwrap()).unwrap();
        let storage = value
            .get("storage")
            .and_then(serde_json::Value::as_object)
            .expect("checked wire-v11 storage");
        assert_eq!(
            storage
                .get("variables")
                .and_then(serde_json::Value::as_array)
                .map(Vec::len),
            Some(4)
        );
        assert!(
            storage
                .get("conditions")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|conditions| !conditions.is_empty())
        );
        assert!(
            storage
                .get("discrete_real_equations")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|equations| equations.len() == 1),
            "the discrete Real when-assignment must remain in B.1b"
        );
        assert!(
            storage
                .get("discrete_value_owners")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|owners| owners.len() == 1),
            "the Integer when-assignment must remain in B.1c"
        );
        assert!(
            storage
                .get("event_actions")
                .and_then(serde_json::Value::as_array)
                .is_some_and(Vec::is_empty),
            "ordinary when-assignments must not become flow event actions"
        );
        assert!(
            storage
                .get("initialization_equation_operations")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|operations| !operations.is_empty())
        );
    }

    #[test]
    fn test_solve_ir_rendering_preserves_tensor_nodes_from_native_dae() {
        let source = r#"
            model TensorTargetDemo
              Real omega[2](start={0, 0});
              parameter Real J[2,2] = [2, 0; 0, 4];
              parameter Real tau[2] = {8, 20};
            equation
              J * der(omega) = tau;
            end TensorTargetDemo;
        "#;

        let result = Compiler::new()
            .model("TensorTargetDemo")
            .compile_str(source, "TensorTargetDemo.mo")
            .expect("tensor target demo should compile");

        let solve_json = result
            .to_ir_json(TemplateIr::Solve)
            .expect("Solve IR JSON should render");
        assert!(
            solve_json.contains("\"LinSolve\""),
            "Solve JSON should preserve the tensor LinSolve node from the native DAE: {solve_json}"
        );

        let rendered = result
            .render_template_str_with_name_and_ir(
                "{{ solve_blocks.continuous.derivative_rhs.tensor_node_count }}",
                "TensorTargetDemo",
                TemplateIr::Solve,
            )
            .expect("Solve template should render");
        assert_eq!(
            rendered.trim(),
            "1",
            "Solve templates should see tensor nodes before scalar fallback"
        );
    }

    #[test]
    fn test_render_template_exposes_orbit_algebraics_from_native_dae() {
        let source = r#"
            model SatelliteOrbit2D
              parameter Real mu = 398600.4418;
              parameter Real r0 = 7000;
              parameter Real v0 = sqrt(mu / r0);
              Real rx(start = r0, fixed = true);
              Real ry(start = 0, fixed = true);
              Real vx(start = 0, fixed = true);
              Real vy(start = v0, fixed = true);
              Real inv_r;
              Real inv_v2;
              Real inv_h;
              Real inv_energy;
              Real inv_a;
              Real inv_rv;
              Real inv_ex;
              Real inv_ey;
              Real inv_ecc;
            equation
              der(rx) = vx;
              der(ry) = vy;
              inv_r = sqrt(rx * rx + ry * ry);
              inv_v2 = vx * vx + vy * vy;
              inv_h = rx * vy - ry * vx;
              inv_energy = 0.5 * inv_v2 - mu / inv_r;
              inv_a = 1 / (2 / inv_r - inv_v2 / mu);
              inv_rv = rx * vx + ry * vy;
              inv_ex = ((inv_v2 - mu / inv_r) * rx - inv_rv * vx) / mu;
              inv_ey = ((inv_v2 - mu / inv_r) * ry - inv_rv * vy) / mu;
              inv_ecc = sqrt(inv_ex * inv_ex + inv_ey * inv_ey);
              der(vx) = -mu * rx / (inv_r ^ 3);
              der(vy) = -mu * ry / (inv_r ^ 3);
            end SatelliteOrbit2D;
        "#;

        let result = Compiler::new()
            .model("SatelliteOrbit2D")
            .compile_str(source, "orbit.mo")
            .expect("compilation should succeed");
        let rendered = result
            .render_template_str(
                "{% for variable in dae.variables %}{% if variable.role == \"algebraic\" %}{{ variable.name }}\n{% endif %}{% endfor %}",
            )
            .expect("template render should succeed");

        for expected in [
            "inv_r",
            "inv_v2",
            "inv_h",
            "inv_energy",
            "inv_a",
            "inv_rv",
            "inv_ex",
            "inv_ey",
            "inv_ecc",
        ] {
            assert!(
                rendered.lines().any(|line| line.trim() == expected),
                "expected algebraic `{expected}` in template output; got:\n{rendered}"
            );
        }
    }

    #[test]
    fn test_dae_template_rendering_does_not_lower_solve_ir() {
        let source = r#"
            model DaeOnlyTemplate
              parameter Real p = 2;
              Real x[2](start = {1, 2});
            equation
              der(x) = {-p * x[1], -p * x[2]};
            end DaeOnlyTemplate;
        "#;

        let result = Compiler::new()
            .model("DaeOnlyTemplate")
            .compile_str(source, "DaeOnlyTemplate.mo")
            .expect("compilation should succeed");
        let rendered = result
            .render_template_str_with_name_and_ir(
                "{{ dae.systems.continuous.owners | length }} {% for variable in dae.variables %}{% if variable.role == \"state\" %}{{ variable.value_type.dimensions | join(\",\") }}{% endif %}{% endfor %}",
                "DaeOnlyTemplate",
                TemplateIr::Dae,
            )
            .expect("DAE template should render from native DAE context");

        assert_eq!(rendered.trim(), "1 2");
    }

    #[test]
    fn non_materialized_family_is_exposed_only_as_a_structured_owner() {
        let source = r#"
            model CascadedDaeTemplate
              constant Integer N = 8;
              Real x[N](each start = 1.0);
            equation
              der(x[1]) = 1.0 - x[1];
              for i in 2:N loop
                der(x[i]) = x[i - 1] - x[i];
              end for;
            end CascadedDaeTemplate;
        "#;
        let result = Compiler::new()
            .model("CascadedDaeTemplate")
            .compile_str(source, "CascadedDaeTemplate.mo")
            .expect("cascaded family should compile");

        let rendered = result
            .render_template_str(
                "{% for owner in dae.systems.continuous.owners %}{% if owner.kind == \"structured\" %}structured:{{ owner.scalar_rows }}:{{ owner.bodies | length }}{% else %}residual:1:0{% endif %}\n{% endfor %}",
            )
            .expect("checked DAE projection must expose canonical semantic owners");
        assert!(
            rendered.lines().any(|line| line == "structured:7:1"),
            "the compact 2:8 family must remain one seven-row owner:\n{rendered}"
        );
    }

    #[test]
    fn test_solve_template_dae_context_preserves_array_equation_ownership() {
        let source = r#"
            model SolveTemplateDaeContext
              parameter Integer N = 2;
              Real x[N](start = {1, 2});
            equation
              der(x) = {-x[1], -x[N]};
            end SolveTemplateDaeContext;
        "#;

        let result = Compiler::new()
            .model("SolveTemplateDaeContext")
            .compile_str(source, "SolveTemplateDaeContext.mo")
            .expect("compilation should succeed");
        let rendered = result
            .render_template_str_with_name_and_ir(
                "{% for owner in dae.systems.continuous.owners %}{% if owner.kind == \"structured\" %}structured:{{ owner.scalar_rows }}{% else %}residual:1{% endif %} {% endfor %}",
                "SolveTemplateDaeContext",
                TemplateIr::Solve,
            )
            .expect("Solve template should expose the checked DAE projection");

        assert_eq!(
            rendered.trim(),
            "structured:2",
            "Solve templates must not receive a scalarized compatibility DAE"
        );
    }

    #[test]
    fn test_strict_reachable_requested_success_ignores_unreachable_failures() {
        let source = r#"
            package P
              model Good
                Real x(start=0);
              equation
                der(x) = 1;
              end Good;

              model BadNeedsInner
                outer Real shared;
              equation
                shared = 1;
              end BadNeedsInner;
            end P;
        "#;

        let result = Compiler::new()
            .model("P.Good")
            .compile_str(source, "test.mo");
        assert!(
            result.is_ok(),
            "Compilation failed unexpectedly: {:?}",
            result.err()
        );
    }

    #[test]
    fn test_strict_reachable_requested_failure_excludes_unreachable_context() {
        let source = r#"
            package P
              model Good
                Real x(start=0);
              equation
                der(x) = 1;
              end Good;

              model BadNeedsInner
                outer Real shared;
              equation
                shared = 1;
              end BadNeedsInner;

              model BadNeedsInner2
                outer Real shared2;
              equation
                shared2 = 2;
              end BadNeedsInner2;
            end P;
        "#;

        let err = Compiler::new()
            .model("P.BadNeedsInner")
            .compile_str(source, "test.mo")
            .expect_err("Requested model should fail");
        let msg = err.to_string();
        assert!(!msg.contains("Related failures"));
        assert!(!msg.contains("P.BadNeedsInner2"));
    }

    #[test]
    fn test_strict_reachable_fails_when_instantiated_dependency_fails() {
        let source = r#"
            package P
              model BadDep
                outer Real shared;
              equation
                shared = 1;
              end BadDep;

              model Root
                BadDep dep;
                Real x(start=0);
              equation
                der(x) = 1;
              end Root;
            end P;
        "#;

        let err = Compiler::new()
            .model("P.Root")
            .compile_str(source, "test.mo")
            .expect_err("reachable dependency failure must fail strict compile");
        let msg = err.to_string();
        assert!(
            msg.contains("requires inner declarations"),
            "actual message: {msg}"
        );
        assert!(msg.contains("shared"), "actual message: {msg}");
    }
}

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
