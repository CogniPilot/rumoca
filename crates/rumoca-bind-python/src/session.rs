//! The reusable [`Session`], which owns source roots and compiler caches for
//! the Python API.

use pyo3::prelude::*;
use pyo3::types::PyType;
use rumoca_compile::compile::{ParsedSourceDocument, SessionConfig, SourceRootKind};
use rumoca_compile::source_roots::{parse_source_root_with_cache, source_root_source_set_key};
use std::path::Path;

use crate::diagnostics::Diagnostic;
use crate::error::{ApiError, ApiResult};
use crate::model::{Model, RecompileContext, SimConfig};
use crate::{
    CompileSession, PyRuntimeStringError, Source, compile_source_in_session,
    project_configured_source_roots, resolve_source_root_paths,
};

/// A reusable compiler session that retains loaded source roots and caches
/// across calls.
#[pyclass(module = "rumoca", unsendable)]
pub struct Session {
    session: CompileSession,
    tasks: crate::inputs::FileOperations,
    source_root_paths: Vec<String>,
    effective_source_root_paths: Vec<String>,
    /// Put rumoca's embedded numerics packages on the path (`numerics=True`).
    numerics: bool,
}

impl Session {
    fn build(source_root_paths: Vec<String>, numerics: bool) -> Self {
        let effective_source_root_paths = resolve_source_root_paths(&source_root_paths);
        Self {
            tasks: crate::inputs::FileOperations::new(numerics),
            session: CompileSession::new(SessionConfig {
                user_numerics: numerics,
                ..SessionConfig::default()
            }),
            source_root_paths,
            effective_source_root_paths,
            numerics,
        }
    }

    fn sync(&mut self) {
        self.effective_source_root_paths = resolve_source_root_paths(&self.source_root_paths);
    }

    fn load_file(&mut self, path: &str, model: Option<&str>) -> ApiResult<Model> {
        self.sync();
        // Read the source ourselves (rather than `compile_file_in_session`) so we
        // can retain it on the Model for structural recompiles.
        let source = std::fs::read_to_string(path)
            .map_err(|e| ApiError::Compile(format!("Failed to read {path}: {e}")))?;
        let (result, name) = compile_source_in_session(
            &mut self.session,
            &source,
            model,
            Source::File(path),
            &self.effective_source_root_paths,
        )
        .map_err(compile_err)?;
        Ok(Model::new(
            name,
            result,
            RecompileContext {
                source,
                filename: path.to_string(),
                roots: self.effective_source_root_paths.clone(),
                numerics: self.numerics,
            },
        ))
    }

    fn library_catalog(&mut self, path: &Path) -> ApiResult<(String, crate::library::Catalog)> {
        let path = path
            .canonicalize()
            .map_err(|error| ApiError::Compile(format!("{}: {error}", path.display())))?;
        let entry = if path.is_dir() {
            path.join("package.mo")
        } else {
            path.clone()
        };
        let text = std::fs::read_to_string(&entry)
            .map_err(|error| ApiError::Compile(format!("{}: {error}", entry.display())))?;
        let entry = ParsedSourceDocument::parse(entry.to_string_lossy(), text)
            .map_err(|error| ApiError::Compile(format!("{error:#}")))?;
        let name = crate::library::package_name(entry.definition())?;
        let root = if path.is_file() && path.file_name().is_some_and(|name| name == "package.mo") {
            path.parent().unwrap_or(&path)
        } else {
            &path
        };
        let documents = parse_source_root_with_cache(root)
            .map_err(|error| ApiError::Compile(format!("{error:#}")))?
            .documents;
        let mut catalog = crate::library::Catalog::new();
        for document in &documents {
            crate::library::collect(document.definition(), &mut catalog);
        }
        let root = root.to_string_lossy().into_owned();
        self.session.compiler.replace_in_memory_source_set(
            &source_root_source_set_key(&root),
            SourceRootKind::External,
            documents,
            None,
        );
        if !self.source_root_paths.contains(&root) {
            self.source_root_paths.push(root);
        }
        Ok((name, catalog))
    }
}

#[pymethods]
impl Session {
    #[new]
    #[pyo3(signature = (roots=None, *, workspace=None, numerics=false))]
    fn new(
        roots: Option<Vec<String>>,
        workspace: Option<&str>,
        numerics: bool,
    ) -> std::result::Result<Self, PyRuntimeStringError> {
        let explicit = roots.unwrap_or_default();
        let resolved =
            project_configured_source_roots(explicit, workspace, None, None, "simulate")?;
        Ok(Self::build(resolved, numerics))
    }

    /// Build a session, compile the model, and read the solver config from a
    /// `rumoca-scenario*.toml` file in one call, returning `(session, model,
    /// config)`. The model's `.mo` and source roots are resolved relative to the
    /// scenario file; `config` carries its solver, dt and tolerances, and the model carries its parameters — pass it to
    /// `model.simulate(..., config=config)`. (The scenario's `t_end` is the sim
    /// span, supplied to `simulate(t=...)`, so it is not part of `config`.)
    #[classmethod]
    #[pyo3(signature = (path, *, numerics=false))]
    fn from_scenario(
        _cls: &Bound<'_, PyType>,
        path: &Bound<'_, PyAny>,
        numerics: bool,
    ) -> ApiResult<(Session, Model, SimConfig)> {
        let path = crate::path_string(path)?;
        let scenario_path = Path::new(&path);
        let text = std::fs::read_to_string(scenario_path)
            .map_err(|e| ApiError::Compile(format!("Failed to read {path}: {e}")))?;
        let config = rumoca_compile::scenario::parse_scenario_config_file(&text)
            .map_err(|e| ApiError::Compile(e.to_string()))?;
        let roots =
            rumoca_compile::scenario::scenario_source_root_paths_for_file(scenario_path, &config);
        let model_name = config
            .model
            .name
            .ok_or_else(|| ApiError::Compile(format!("scenario {path:?} has no [model] name")))?;
        let model_file = config
            .model
            .file
            .ok_or_else(|| ApiError::Compile(format!("scenario {path:?} has no [model] file")))?;

        // Resolve the .mo and source roots relative to the scenario file's dir.
        let base = scenario_path.parent().unwrap_or_else(|| Path::new("."));
        let model_path = base.join(&model_file).to_string_lossy().into_owned();
        let mut session = Self::build(roots, numerics);
        let model = session.load_file(&model_path, Some(model_name.as_str()))?;
        let model =
            model.with_checked_params(&config.parameters.into_iter().collect::<Vec<_>>())?;
        let config = SimConfig {
            solver: config.sim.solver,
            rtol: config.sim.rtol,
            atol: config.sim.atol,
            dt: config.sim.dt,
            max_wall_seconds: None,
        };
        Ok((session, model, config))
    }

    /// Execute a `rumoca-scenario*.toml` through the same public scenario
    /// surface as the native CLI, reusing this session's source roots and
    /// compiler cache.
    #[pyo3(signature = (path, *, overrides=None))]
    #[cfg(not(target_arch = "wasm32"))]
    fn run_scenario(
        &mut self,
        path: &Bound<'_, PyAny>,
        overrides: Option<&Bound<'_, pyo3::types::PyDict>>,
    ) -> ApiResult<crate::scenario::ScenarioResult> {
        self.sync();
        let path = crate::path_string(path)?;
        crate::scenario::run_scenario_in_session(
            &mut self.tasks,
            &self.effective_source_root_paths,
            &path,
            overrides,
        )
    }

    /// Compile a model file with this session and write a codegen target to a
    /// directory. This is the build-system-friendly API for CMake/Nix steps.
    #[pyo3(signature = (path, model, target, output, *, roots=None))]
    #[cfg(not(target_arch = "wasm32"))]
    fn codegen_file(
        &mut self,
        path: &Bound<'_, PyAny>,
        model: &str,
        target: &str,
        output: &Bound<'_, PyAny>,
        roots: Option<Vec<String>>,
    ) -> ApiResult<Vec<String>> {
        self.sync();
        let path = crate::path_string(path)?;
        let output = crate::path_string(output)?;
        crate::scenario::codegen_file_in_session(
            &mut self.tasks,
            &self.effective_source_root_paths,
            &path,
            model,
            target,
            &output,
            &roots.unwrap_or_default(),
        )
    }

    /// The configured source roots.
    #[getter]
    fn roots(&self) -> Vec<String> {
        self.source_root_paths.clone()
    }

    /// Load a package directory or a Modelica package file.
    fn load_library(
        slf: Py<Self>,
        py: Python<'_>,
        path: &Bound<'_, PyAny>,
    ) -> ApiResult<Py<PyAny>> {
        let path = crate::path_string(path)?;
        let (name, catalog) = slf.borrow_mut(py).library_catalog(Path::new(&path))?;
        python_library(py, slf, &name, catalog)
    }

    /// Load a Modelica package from inline source.
    fn loads_library(slf: Py<Self>, py: Python<'_>, source: &str) -> ApiResult<Py<PyAny>> {
        let entry = ParsedSourceDocument::parse("library.mo", source)
            .map_err(|error| ApiError::Compile(format!("{error:#}")))?;
        let name = crate::library::package_name(entry.definition())?;
        let mut catalog = crate::library::Catalog::new();
        crate::library::collect(entry.definition(), &mut catalog);
        let filename = format!("rumoca-python-library-{name}.mo");
        slf.borrow_mut(py)
            .session
            .compiler
            .update_document(&filename, source);
        python_library(py, slf, &name, catalog)
    }

    /// Compile a model from a file and return a [`Model`].
    #[pyo3(signature = (path, *, model=None))]
    fn load(&mut self, path: &Bound<'_, PyAny>, model: Option<&str>) -> ApiResult<Model> {
        let path = crate::path_string(path)?;
        self.load_file(&path, model)
    }

    /// Compile a model from inline source and return a [`Model`].
    #[pyo3(signature = (source, *, model=None, filename=None))]
    fn loads(
        &mut self,
        source: &str,
        model: Option<&str>,
        filename: Option<&str>,
    ) -> ApiResult<Model> {
        self.sync();
        let filename = filename.unwrap_or("input.mo");
        let (result, name) = compile_source_in_session(
            &mut self.session,
            source,
            model,
            Source::Inline(filename),
            &self.effective_source_root_paths,
        )
        .map_err(compile_err)?;
        Ok(Model::new(
            name,
            result,
            RecompileContext {
                source: source.to_string(),
                filename: filename.to_string(),
                roots: self.effective_source_root_paths.clone(),
                numerics: self.numerics,
            },
        ))
    }

    fn clear(&mut self) {
        self.session = CompileSession::new(SessionConfig {
            user_numerics: self.numerics,
            ..SessionConfig::default()
        });
    }

    fn __repr__(&self) -> String {
        format!("Session(roots={})", self.source_root_paths.len())
    }
}

fn python_library(
    py: Python<'_>,
    session: Py<Session>,
    name: &str,
    catalog: crate::library::Catalog,
) -> ApiResult<Py<PyAny>> {
    let constructor = py.import("rumoca._library")?.getattr("_native_library")?;
    Ok(constructor
        .call1((
            session,
            name,
            serde_json::Value::Object(catalog).to_string(),
        ))?
        .unbind())
}

/// Map an internal compile error to a typed [`ApiError::Compile`].
fn compile_err(err: PyRuntimeStringError) -> ApiError {
    ApiError::Compile(err.0)
}

/// Validate a model file, returning all diagnostics. Never raises on model
/// errors (only on I/O failure reading the file).
#[pyfunction]
#[pyo3(signature = (path, *, model=None))]
pub fn validate(
    path: &Bound<'_, PyAny>,
    model: Option<&str>,
) -> std::result::Result<Vec<Diagnostic>, PyRuntimeStringError> {
    let path =
        crate::path_string(path).map_err(|error| PyRuntimeStringError(format!("{error}")))?;
    let source = std::fs::read_to_string(&path)
        .map_err(|e| PyRuntimeStringError(format!("Failed to read {path}: {e}")))?;
    let _ = model;
    Ok(crate::diagnostics_for_source(&source, &path))
}

/// Validate inline source, returning all diagnostics. Never raises on model
/// errors.
#[pyfunction]
#[pyo3(signature = (source, *, model=None, filename=None))]
pub fn validate_source(
    source: &str,
    model: Option<&str>,
    filename: Option<&str>,
) -> Vec<Diagnostic> {
    let _ = model;
    crate::diagnostics_for_source(source, filename.unwrap_or("input.mo"))
}

#[cfg(test)]
mod tests {
    use super::Session;

    /// `Session(numerics=...)` reaches the compile session: user documents may
    /// load the embedded numerics packages exactly when the switch is on.
    #[test]
    fn the_numerics_switch_reaches_the_compile_session() {
        for numerics in [false, true] {
            let session = Session::build(Vec::new(), numerics);
            assert_eq!(session.numerics, numerics);
            assert_eq!(session.session.compiler.user_numerics(), numerics);
        }
    }
}
