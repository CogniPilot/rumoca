// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use pyo3::{
    exceptions::{PyOSError, PyValueError},
    prelude::*,
    types::PyBytes,
};
use rumoca_import_robot::{
    package::{Options, Package},
    report::Finding,
};
use std::path::PathBuf;

/// An import issue, its source element and a suggested repair.
#[pyclass(frozen, get_all, module = "rumoca")]
struct ImportFinding {
    level: String,
    code: String,
    element: String,
    message: String,
    repair: String,
}

impl From<&Finding> for ImportFinding {
    fn from(f: &Finding) -> Self {
        Self {
            level: f.level.name().into(),
            code: f.code.into(),
            element: f.element.clone(),
            message: f.message.clone(),
            repair: f.repair.clone(),
        }
    }
}

#[pymethods]
impl ImportFinding {
    fn __repr__(&self) -> String {
        format!(
            "{} [{}] {} — {} {}",
            self.level, self.code, self.element, self.message, self.repair
        )
    }
}

/// An in-memory Modelica package with assets. Inspect findings before writing.
#[pyclass(frozen, module = "rumoca")]
struct RobotImport {
    package: Package,
}

#[pymethods]
impl RobotImport {
    #[getter]
    fn name(&self) -> &str {
        &self.package.name
    }
    #[getter]
    fn source(&self) -> &str {
        &self.package.source
    }
    #[getter]
    fn complete(&self) -> bool {
        self.package.report.complete()
    }
    #[getter]
    fn has_errors(&self) -> bool {
        self.package.report.has_errors()
    }
    #[getter]
    fn findings(&self) -> Vec<ImportFinding> {
        self.package
            .report
            .findings
            .iter()
            .map(ImportFinding::from)
            .collect()
    }
    /// Names of joints in Modelica command vector order.
    #[getter]
    fn command_joints(&self) -> Vec<String> {
        self.package.report.command_joints.clone()
    }
    /// Sensor name, first Modelica index (one-based), and channel width.
    #[getter]
    fn sensor_channels(&self) -> Vec<(String, usize, usize)> {
        self.package
            .report
            .sensor_channels
            .iter()
            .map(|c| (c.name.clone(), c.first, c.width))
            .collect()
    }
    #[getter]
    fn glb<'py>(&self, py: Python<'py>) -> Bound<'py, PyBytes> {
        PyBytes::new(py, &self.package.glb)
    }
    #[getter]
    fn thumbnail<'py>(&self, py: Python<'py>) -> Bound<'py, PyBytes> {
        PyBytes::new(py, &self.package.thumbnail)
    }

    /// Write to a new directory named after this package. Return the path of package.mo.
    fn write(&self, py: Python<'_>, directory: PathBuf) -> PyResult<PathBuf> {
        py.detach(|| self.package.write(&directory))
            .map_err(|err| PyOSError::new_err(format!("{err:#}")))?;
        Ok(directory.join("package.mo"))
    }
    fn __repr__(&self) -> String {
        format!(
            "RobotImport({:?}, {} findings)",
            self.name(),
            self.package.report.findings.len()
        )
    }
}

fn options(within: &str, asset_roots: Option<Vec<PathBuf>>, strict: bool) -> Options {
    Options {
        within: within.into(),
        asset_root: asset_roots.unwrap_or_default(),
        strict,
    }
}

/// Import MJCF XML or a compatible binary MJB. Optionally attach visual assets from another MJCF.
#[pyfunction]
#[pyo3(signature=(path, *, name="ImportedRobot", within="", asset_roots=None, strict=false, visual_source=None))]
fn import_mjcf(
    py: Python<'_>,
    path: PathBuf,
    name: &str,
    within: &str,
    asset_roots: Option<Vec<PathBuf>>,
    strict: bool,
    visual_source: Option<PathBuf>,
) -> PyResult<RobotImport> {
    let options = options(within, asset_roots, strict);
    py.detach(|| {
        rumoca_import_mjcf::import_with_visuals(&path, name, &options, visual_source.as_deref())
    })
    .map(|package| RobotImport { package })
    .map_err(|err| PyValueError::new_err(format!("{err:#}")))
}

/// Import a Gazebo SDFormat robot and its local assets without executing plugins.
#[pyfunction]
#[pyo3(signature=(path, *, name="ImportedRobot", within="", asset_roots=None, strict=false))]
fn import_sdf(
    py: Python<'_>,
    path: PathBuf,
    name: &str,
    within: &str,
    asset_roots: Option<Vec<PathBuf>>,
    strict: bool,
) -> PyResult<RobotImport> {
    let options = options(within, asset_roots, strict);
    py.detach(|| rumoca_import_sdf::import(&path, name, &options))
        .map(|package| RobotImport { package })
        .map_err(|err| PyValueError::new_err(format!("{err:#}")))
}

/// Import an HCDF robot and its local assets without executing plugins.
#[pyfunction]
#[pyo3(signature=(path, *, name="ImportedRobot", within="", asset_roots=None, strict=false))]
fn import_hcdf(
    py: Python<'_>,
    path: PathBuf,
    name: &str,
    within: &str,
    asset_roots: Option<Vec<PathBuf>>,
    strict: bool,
) -> PyResult<RobotImport> {
    let options = options(within, asset_roots, strict);
    py.detach(|| rumoca_import_hcdf::import(&path, name, &options))
        .map(|package| RobotImport { package })
        .map_err(|err| PyValueError::new_err(format!("{err:#}")))
}

pub(super) fn register(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_class::<ImportFinding>()?;
    m.add_class::<RobotImport>()?;
    m.add_function(wrap_pyfunction!(import_mjcf, m)?)?;
    m.add_function(wrap_pyfunction!(import_sdf, m)?)?;
    m.add_function(wrap_pyfunction!(import_hcdf, m)?)?;
    Ok(())
}
