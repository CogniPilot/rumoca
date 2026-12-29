// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Front end shared by Rust callers, the command line and the Python bindings.
use crate::{
    assembly::{Assembly, Pose},
    assets::{Cache, Roots},
    colliders, modelica, preview,
    report::Report,
    tree::Tree,
};
use anyhow::{Context, Result, ensure};
use clap::Parser;
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
};

#[derive(Clone, Debug, Default, clap::Args)]
pub struct Options {
    /// Parent Modelica package, e.g. RumPakStd.Entities.
    #[arg(long, default_value = "")]
    pub within: String,
    /// Additional local resource directories. May be repeated.
    #[arg(long)]
    pub asset_root: Vec<PathBuf>,
    /// Reject any unsupported feature or missing input before writing.
    #[arg(long)]
    pub strict: bool,
}

#[derive(Parser)]
pub struct Command {
    /// Robot description file.
    pub input: PathBuf,
    /// New Modelica package directory. The last component is its class name.
    pub output: PathBuf,
    #[command(flatten)]
    pub options: Options,
}

pub type Importer = fn(&Path, &str, &Options) -> Result<Package>;

impl Command {
    pub fn run(import: Importer) -> Result<()> {
        let args = Self::parse();
        let package = import(&args.input, package_name(&args.output)?, &args.options)?;
        package.publish(&args.output)
    }
}

pub fn package_name(path: &Path) -> Result<&str> {
    path.file_name()
        .and_then(|v| v.to_str())
        .context("expected a UTF-8 package directory name")
}

/// A complete in-memory build. The strict check is performed before publication.
pub struct Package {
    pub name: String,
    pub source: String,
    pub order: String,
    pub glb: Vec<u8>,
    pub thumbnail: Vec<u8>,
    pub metadata: Value,
    pub report: Report,
    pub license: Option<String>,
}

fn recover(robot: &mut Assembly, error: anyhow::Error) -> Result<Tree> {
    ensure!(!robot.links.is_empty(), "no links to import. {error:#}");
    robot.report.error("structure.tree","robot",format!("Cannot assemble the tree. {error:#}"),
        "Inspect parents, joints and couplings. The fallback treats all links as fixed to the first frame.");
    let root = robot.links[0].name.clone();
    for (i, link) in robot.links.iter_mut().enumerate() {
        if i > 0 {
            link.parent = Some(root.clone());
            link.name = format!("part_{i}_{root}");
        } else {
            link.parent = None;
        }
        if link.mount.validate().is_err() {
            link.mount = Pose::IDENTITY;
        }
        link.joint = None;
    }
    robot.fixed_base = true;
    Tree::assemble(robot)
}

fn valid_name(name: &str) -> bool {
    rumoca_core::is_plain_identifier(name)
        && !matches!(
            name,
            "algorithm"
                | "and"
                | "annotation"
                | "block"
                | "break"
                | "class"
                | "connect"
                | "connector"
                | "constant"
                | "constrainedby"
                | "der"
                | "discrete"
                | "each"
                | "else"
                | "elseif"
                | "elsewhen"
                | "encapsulated"
                | "end"
                | "enumeration"
                | "equation"
                | "expandable"
                | "extends"
                | "external"
                | "false"
                | "final"
                | "flow"
                | "for"
                | "function"
                | "if"
                | "import"
                | "impure"
                | "in"
                | "initial"
                | "inner"
                | "input"
                | "loop"
                | "model"
                | "not"
                | "operator"
                | "or"
                | "outer"
                | "output"
                | "package"
                | "parameter"
                | "partial"
                | "protected"
                | "public"
                | "pure"
                | "record"
                | "redeclare"
                | "replaceable"
                | "return"
                | "stream"
                | "then"
                | "true"
                | "type"
                | "when"
                | "while"
                | "within"
        )
}

/// A package path none of whose names is empty or reserved.
fn valid_parent(path: &str) -> bool {
    rumoca_core::is_plain_class_path(path)
        && rumoca_core::split_path_with_indices(path)
            .into_iter()
            .all(valid_name)
}

pub fn build(mut robot: Assembly, roots: Roots, name: &str, options: &Options) -> Result<Package> {
    ensure!(
        valid_name(name),
        "expected a plain Modelica package name, got {name}"
    );
    ensure!(
        options.within.is_empty() || valid_parent(&options.within),
        "invalid Modelica parent path"
    );
    let mut tree = Tree::assemble(&robot).or_else(|e| recover(&mut robot, e))?;
    let mut report = std::mem::take(&mut robot.report);
    crate::closure::prepare(&mut tree, &robot.closures, &mut report);
    tree.check_mass(&mut report, robot.fixed_base);
    if tree.needs_inertia(robot.fixed_base) && tree.closures.iter().any(|c| !c.reduced) {
        report.error(
            "closure.kinematic",
            "System",
            "Prescribed motion reports the nonlinear closure residual only.",
            "Supply inertial data for the constrained solve or prescribe a compatible trajectory.",
        );
    }
    if let Some([x, y, z]) = robot.gravity
        && (x != 0. || y != 0. || z > 0.)
    {
        report.warn(
            "world.gravity",
            "robot",
            "The uniform world supports downward gravity only.",
            "Set the desired gravity vector on Plant.",
        );
        robot.gravity = None;
    }
    if tree.needs_inertia(robot.fixed_base) {
        if !robot.sensors.is_empty() {
            report.warn(
                "sensor.motion",
                "System",
                "Only the link poses are available on the kinematic entity.",
                "Add inertial properties to generate the sensor outputs.",
            );
        }
    } else {
        tree.sensors = crate::sensors::Suite::prepare(&tree, &robot.sensors, &mut report);
        report.sensor_channels = tree.sensors.layout();
        report.command_joints = tree
            .joints
            .iter()
            .filter(|j| j.controller.is_some())
            .map(|j| j.name.clone())
            .collect();
    }
    let mut cache = Cache::new(roots);
    let colliders = colliders::prepare(&mut tree, &robot, &mut cache, &mut report)?;
    let (glb, preview) = preview::generate(&tree, &mut cache, &mut report)?;
    let (source, order) = modelica::source(name, &options.within, &robot, &tree, &colliders)?;
    let links: Vec<_> = tree.bodies.iter().map(|b| &b.name).collect();
    let metadata = json!({"name":name,"entry":"Example",
        "visualization":{"links":links},
        "preview":{"distance":(preview.radius*3.).max(0.01),"height":preview.height}});
    if options.strict {
        report.strict()?;
    }
    Ok(Package {
        name: name.into(),
        source,
        order,
        glb,
        thumbnail: preview.bytes,
        metadata,
        report,
        license: robot.license,
    })
}

impl Package {
    pub fn publish(&self, directory: &Path) -> Result<()> {
        for item in &self.report.findings {
            eprintln!("{item}");
        }
        self.write(directory)?;
        println!(
            "Wrote {} including preview.webp and import-report.json",
            directory.display()
        );
        Ok(())
    }

    /// Write into a sibling staging directory. Refuse to overwrite an existing
    /// package and leave no partially written package on an I/O error.
    pub fn write(&self, directory: &Path) -> Result<()> {
        ensure!(
            valid_name(&self.name) && package_name(directory)? == self.name,
            "target directory must match the package name {}",
            self.name
        );
        ensure!(
            !directory.try_exists()?,
            "output already exists: {}",
            directory.display()
        );
        let parent = directory
            .parent()
            .filter(|p| !p.as_os_str().is_empty())
            .unwrap_or(Path::new("."));
        fs::create_dir_all(parent)?;
        let staged = tempfile::Builder::new()
            .prefix(".rumoca-import-")
            .tempdir_in(parent)?;
        let root = staged.path();
        let visual = root.join("Resources/Visualization");
        fs::create_dir_all(&visual)?;
        fs::write(root.join("package.mo"), &self.source)?;
        fs::write(root.join("package.order"), &self.order)?;
        fs::write(
            root.join("model.json"),
            serde_json::to_vec_pretty(&self.metadata)?,
        )?;
        fs::write(
            root.join("import-report.json"),
            serde_json::to_vec_pretty(&self.report)?,
        )?;
        if let Some(license) = &self.license {
            fs::write(root.join("Resources/NOTICE"), license)?;
        }
        fs::write(visual.join(format!("{}.glb", self.name)), &self.glb)?;
        fs::write(visual.join("preview.webp"), &self.thumbnail)?;
        fs::rename(root, directory)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::valid_parent;

    #[test]
    fn a_parent_path_has_only_plain_unreserved_names() {
        for path in ["Robots", "My_Lib.Robots.Arms"] {
            assert!(valid_parent(path), "{path}");
        }
        for path in [
            "", ".A", "A.", "A..B", "A.end", "A.b c", "A[1.5].B", "A.'x.y'",
        ] {
            assert!(!valid_parent(path), "{path}");
        }
    }
}
