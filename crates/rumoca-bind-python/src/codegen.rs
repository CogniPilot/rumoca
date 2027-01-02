//! Typed codegen output: generated files with paths and content.

use pyo3::prelude::*;
use pyo3::types::PyList;
use rumoca_compile::codegen::targets::RenderedTargetFile;
use rumoca_compile::compile_products::{OutputRecord, publish_rendered_files};
use std::path::{Path, PathBuf};

use crate::PyRuntimeStringError;

/// A single generated file (path relative to the output root + its content).
#[pyclass(module = "rumoca")]
#[derive(Clone)]
pub struct GeneratedFile {
    #[pyo3(get)]
    pub path: String,
    #[pyo3(get)]
    pub content: String,
}

#[pymethods]
impl GeneratedFile {
    fn __repr__(&self) -> String {
        format!(
            "GeneratedFile(path={:?}, {} bytes)",
            self.path,
            self.content.len()
        )
    }
}

/// The result of rendering a codegen target — a list of [`GeneratedFile`]s.
///
/// Iterating yields `(path, content)` tuples; `save_all(out)` writes them.
#[pyclass(module = "rumoca")]
#[derive(Clone)]
pub struct CodegenResult {
    #[pyo3(get)]
    pub target: String,
    files: Vec<GeneratedFile>,
    origin: String,
    model: String,
    file_origin: Option<PathBuf>,
}

impl CodegenResult {
    pub(crate) fn new(
        target: String,
        files: Vec<RenderedTargetFile>,
        origin: &str,
        model: &str,
    ) -> Self {
        Self {
            target,
            origin: origin.to_string(),
            model: model.to_string(),
            file_origin: None,
            files: files
                .into_iter()
                .map(|f| GeneratedFile {
                    path: f.path,
                    content: f.content,
                })
                .collect(),
        }
    }

    pub(crate) fn new_file(
        target: String,
        files: Vec<RenderedTargetFile>,
        origin: &Path,
        model: &str,
    ) -> Self {
        let mut result = Self::new(target, files, &origin.to_string_lossy(), model);
        result.file_origin = Some(origin.to_path_buf());
        result
    }

    /// Concatenated content (used by `Model.render` for the single-string view).
    pub(crate) fn joined_content(&self) -> String {
        self.files
            .iter()
            .map(|f| f.content.as_str())
            .collect::<Vec<_>>()
            .join("\n")
    }

    pub(crate) fn save_all_to(
        &self,
        out: &str,
    ) -> std::result::Result<Vec<String>, PyRuntimeStringError> {
        let root = Path::new(out);
        let record = match &self.file_origin {
            Some(origin) => {
                OutputRecord::target(origin, &self.target, Some(&self.model), Some(root))
            }
            None => OutputRecord::rendered(root, &self.origin, &self.target, &self.model),
        }
        .map_err(|error| PyRuntimeStringError(error.to_string()))?;
        record
            .invalidate()
            .map_err(|error| PyRuntimeStringError(error.to_string()))?;
        self.publish_with_record(root, &record)
    }

    pub(crate) fn publish_with_record(
        &self,
        root: &Path,
        record: &OutputRecord,
    ) -> std::result::Result<Vec<String>, PyRuntimeStringError> {
        publish_rendered_files(
            record,
            root,
            self.files
                .iter()
                .map(|file| (file.path.clone(), file.content.clone())),
        )
        .map_err(|error| PyRuntimeStringError(error.to_string()))
    }
}

#[pymethods]
impl CodegenResult {
    #[getter]
    fn files(&self) -> Vec<GeneratedFile> {
        self.files.clone()
    }

    #[getter]
    fn paths(&self) -> Vec<String> {
        self.files.iter().map(|f| f.path.clone()).collect()
    }

    fn __len__(&self) -> usize {
        self.files.len()
    }

    fn __iter__(slf: PyRef<'_, Self>, py: Python<'_>) -> PyResult<Py<PyAny>> {
        let tuples = slf.files.iter().map(|f| (&f.path, &f.content));
        let list = PyList::new(py, tuples)?;
        Ok(list.as_any().try_iter()?.into_any().unbind())
    }

    /// Write every file under `out`, creating parent directories. Returns the
    /// list of written paths.
    fn save_all(
        &self,
        out: &Bound<'_, PyAny>,
    ) -> std::result::Result<Vec<String>, PyRuntimeStringError> {
        let out =
            crate::path_string(out).map_err(|error| PyRuntimeStringError(format!("{error}")))?;
        self.save_all_to(&out)
    }

    fn __repr__(&self) -> String {
        format!(
            "CodegenResult(target={:?}, files={})",
            self.target,
            self.files.len()
        )
    }
}
