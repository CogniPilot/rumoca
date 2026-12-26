use std::{fs, path::PathBuf};

use anyhow::{Context, Result};

use super::{ModelOptions, compiler_for_source, ensure_model_file_readable};
use crate::SceneContract;

#[derive(clap::Args, Debug)]
pub struct ComposeArgs {
    #[arg(value_name = "MODELICA_FILE")]
    file: String,
    #[command(flatten)]
    options: ModelOptions,
    /// Class and service declarations supplied by the simulation library.
    #[arg(long)]
    contract: PathBuf,
    /// Render a composition template instead of the JSON manifest.
    #[arg(long)]
    template: Option<PathBuf>,
    /// Inspect another model in this source unit. Returns a JSON array in request order.
    #[arg(long, value_name = "MODEL", conflicts_with = "template")]
    also: Vec<String>,
    /// Output destination (standard output if omitted).
    #[arg(short, long)]
    output: Option<PathBuf>,
}

pub(super) fn run(args: ComposeArgs) -> Result<()> {
    ensure_model_file_readable(&args.file)?;
    let source = fs::read_to_string(&args.file)?;
    let bytes = fs::read(&args.contract).with_context(|| args.contract.display().to_string())?;
    let contract: SceneContract =
        serde_json::from_slice(&bytes).with_context(|| args.contract.display().to_string())?;
    let (compiler, _) = compiler_for_source(&source, &args.file, &args.options, false)?;
    let result = if !args.also.is_empty() {
        let scenes = compiler.inspect_scenes(&source, &args.file, &contract, &args.also)?;
        serde_json::to_string_pretty(&scenes)?
    } else {
        let manifest = compiler.inspect_scene(&source, &args.file, &contract)?;
        if let Some(path) = args.template {
            let template = fs::read_to_string(&path).with_context(|| path.display().to_string())?;
            manifest
                .render_template(&contract, &template)
                .with_context(|| path.display().to_string())?
        } else {
            serde_json::to_string_pretty(&manifest)?
        }
    };
    if let Some(output) = args.output {
        fs::write(&output, result).with_context(|| output.display().to_string())?;
    } else {
        println!("{result}");
    }
    Ok(())
}
