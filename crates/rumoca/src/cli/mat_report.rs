//! Export one explicitly published Modelica matrix. The caller supplies
//! the only filesystem path, independently of the model's output label.

use anyhow::{Context, Result, bail};
use rumoca_sim::{SimMatrixOutput, SimMatrixOutputs};
use std::{io::Write, path::Path};

fn select<'a>(outputs: &'a SimMatrixOutputs, label: Option<&str>) -> Result<&'a SimMatrixOutput> {
    if let Some(label) = label {
        return outputs
            .get(label)
            .with_context(|| format!("the simulation produced no matrix labeled `{label}`"));
    }
    let mut entries = outputs.values();
    let output = entries
        .next()
        .context("the simulation produced no matrix output")?;
    if entries.next().is_some() {
        bail!("the simulation produced multiple matrices, select one with --matrix <LABEL>");
    }
    Ok(output)
}

pub(super) fn write(
    outputs: &SimMatrixOutputs,
    label: Option<&str>,
    destination: &Path,
) -> Result<()> {
    let output = select(outputs, label)?;
    let [rows, cols] = output.shape;
    let bytes = rumoca_mat::level4_write::encode_level4_matrix(
        &output.name,
        rows as usize,
        cols as usize,
        &output.values,
    )?;
    let directory = super::parent_dir_or_current(destination);
    let mut staged = tempfile::NamedTempFile::new_in(directory)
        .with_context(|| format!("prepare MAT output in {}", directory.display()))?;
    staged.write_all(&bytes)?;
    staged
        .persist_noclobber(destination)
        .map_err(|error| error.error)
        .with_context(|| format!("create new MAT output {}", destination.display()))?;
    Ok(())
}
