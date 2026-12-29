//! Bake only the primary ChartLayer. Regional ChartBackdrop images are independent surveys.
mod raster;

use crate::{current, gui};
use anyhow::{Context, Result, ensure};
use glam::Vec3;
use rumoca_core::{Expression, Literal, OpUnary, VarName};
use rumoca_ir_flat::Model;
use std::collections::{BTreeMap, BTreeSet};
use std::ffi::OsString;
use std::fs;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

struct Layer {
    relative: String,
    west: f32,
    south: f32,
    east: f32,
    north: f32,
    bathymetry: bool,
    water: Vec3,
}

fn binding<'a>(model: &'a Model, key: &str) -> Result<&'a Expression> {
    model
        .variables
        .get(&VarName::new(key))
        .and_then(|v| v.binding.as_ref())
        .with_context(|| format!("Missing WorldCharts binding {key}"))
}

fn text<'a>(model: &'a Model, key: &str) -> Result<&'a str> {
    match binding(model, key)? {
        Expression::Literal {
            value: Literal::String(s),
            ..
        } => Ok(s),
        _ => anyhow::bail!("Expected chart text at {key}"),
    }
}

fn coordinate(model: &Model, key: &str) -> Result<f32> {
    let (sign, value) = match binding(model, key)? {
        Expression::Unary {
            op: OpUnary::Minus,
            rhs,
            ..
        } => (-1., rhs.as_ref()),
        value => (1., value),
    };
    match value {
        Expression::Literal {
            value: Literal::Integer(n),
            ..
        } => Ok(sign * *n as f32),
        _ => anyhow::bail!("Expected a chart coordinate at {key}"),
    }
}

fn path(world: &str, file: &str) -> Result<String> {
    let (pack, name) = gui::world_resource_ids(world)?;
    let relative = format!("modelica/packs/{pack}/Worlds/{name}/Resources/Visualization/{file}");
    ensure!(
        super::generated_chart(&relative),
        "Invalid chart output {file}"
    );
    Ok(relative)
}

fn layers(model: &Model) -> Result<Vec<Layer>> {
    let rgb = u32::from_str_radix(text(model, "style.water")?, 16)?;
    let water = Vec3::from_array([16, 8, 0].map(|bits| ((rgb >> bits) & 255) as f32));
    let mut paths = BTreeSet::new();
    let mut layers = Vec::new();
    for name in model.variables.keys() {
        let Some(prefix) = name.as_str().strip_suffix(".world") else {
            continue;
        };
        let world = text(model, name.as_str())?;
        let file = text(model, &format!("{prefix}.file"))?;
        let relative = path(world, file)?;
        ensure!(
            paths.insert(relative.clone()),
            "Duplicate chart output {relative}"
        );
        let bound = |key| coordinate(model, &format!("{prefix}.{key}"));
        let bathymetry = match binding(model, &format!("{prefix}.bathymetry"))? {
            Expression::Literal {
                value: Literal::Boolean(b),
                ..
            } => *b,
            _ => anyhow::bail!("Expected {prefix}.bathymetry to be a Boolean"),
        };
        let layer = Layer {
            relative,
            west: bound("west")?,
            east: bound("east")?,
            south: bound("south")?,
            north: bound("north")?,
            bathymetry,
            water,
        };
        ensure!(
            layer.east > layer.west && layer.north > layer.south,
            "Invalid chart bounds for {world}"
        );
        layers.push(layer);
    }
    ensure!(!layers.is_empty(), "No chart layers in WorldCharts");
    Ok(layers)
}

struct Inputs {
    meshes: Vec<PathBuf>,
    dependencies: Vec<PathBuf>,
}

fn scene_files(
    source: &Path,
    chart: &Path,
    dependencies: &mut Vec<PathBuf>,
) -> Result<BTreeMap<OsString, PathBuf>> {
    let mut meshes = BTreeMap::new();
    if !source.is_dir() {
        return Ok(meshes);
    }
    // Directory time also invalidates the image after removal of a tile.
    dependencies.push(source.to_owned());
    for entry in fs::read_dir(source)? {
        let entry = entry?;
        let file = entry.path();
        let far = file
            .file_stem()
            .is_some_and(|s| s.to_string_lossy().ends_with("-far"));
        match file.extension().and_then(|s| s.to_str()) {
            Some("glb") if !far => {
                meshes.insert(entry.file_name(), file);
            }
            Some("jpg" | "jpeg" | "webp" | "png") if file.file_name() != chart.file_name() => {
                dependencies.push(file);
            }
            _ => {}
        }
    }
    Ok(meshes)
}

impl Inputs {
    fn collect(root: &Path, destination: &Path, relative: &str) -> Result<Self> {
        let chart = Path::new(relative);
        let folder = chart.parent().context("Missing chart directory")?;
        let source = root.join(folder);
        let mut dependencies = [
            "modelica/Rumoca/GUI/package.mo",
            "modelica/packs/RumPakStd/GUI.mo",
            "crates/rumoca-lab-codegen/src/gui.rs",
            "crates/rumoca-lab-codegen/src/meshes.rs",
            "crates/rumoca-lab-codegen/src/meshes/charts.rs",
            "crates/rumoca-lab-codegen/src/meshes/charts/raster.rs",
        ]
        .map(|file| root.join(file))
        .to_vec();
        for pack in fs::read_dir(root.join("modelica/packs"))? {
            let definition = pack?.path().join("Charts.mo");
            if definition.is_file() {
                dependencies.push(definition);
            }
        }
        if let Some(world) = source.parent().and_then(Path::parent) {
            let layout = world.join("Layout.mo");
            if layout.is_file() {
                dependencies.push(layout);
            }
        }
        let mut meshes = scene_files(&source, chart, &mut dependencies)?;
        // A private export always wins over ignored meshes left in the source checkout.
        for asset in super::outputs() {
            let file = Path::new(super::PACK).join(asset);
            if file.parent() == Some(folder) {
                let key = file
                    .file_name()
                    .context("Missing scene filename")?
                    .to_owned();
                meshes.insert(key, destination.join(file));
            }
        }
        ensure!(
            !meshes.is_empty(),
            "Missing chart meshes in {}",
            folder.display()
        );
        Ok(Self {
            meshes: meshes.into_values().collect(),
            dependencies,
        })
    }

    fn fresh(&self, output: &Path) -> bool {
        let inputs = self
            .meshes
            .iter()
            .chain(&self.dependencies)
            .map(PathBuf::as_path)
            .collect::<Vec<_>>();
        current(output, &inputs)
    }
}

fn bake(root: &Path, destination: &Path, layer: &Layer) -> Result<()> {
    let output = destination.join(&layer.relative);
    let inputs = Inputs::collect(root, destination, &layer.relative)?;
    if inputs.fresh(&output) {
        return Ok(());
    }
    let image = raster::render(layer, &inputs.meshes)?;
    let folder = output.parent().context("Missing chart directory")?;
    fs::create_dir_all(folder)?;
    let stage = tempfile::tempdir_in(folder)?;
    let file = stage
        .path()
        .join(output.file_name().context("Missing chart filename")?);
    image.save(&file)?;
    fs::rename(file, &output)?;
    stage.close()?;
    // Publishing in place updates the source directory's timestamp too.
    fs::File::options()
        .write(true)
        .open(output)?
        .set_modified(SystemTime::now())?;
    Ok(())
}

pub(super) fn export(root: &Path, destination: &Path) -> Result<Vec<String>> {
    let layers = layers(&gui::chart_layers(root)?)?;
    layers
        .into_iter()
        .map(|layer| {
            bake(root, destination, &layer)
                .with_context(|| format!("Baking {}", layer.relative))?;
            Ok(layer.relative)
        })
        .collect()
}

#[cfg(test)]
mod tests;
