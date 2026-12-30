use anyhow::Result;
use clap::Parser;
use rumoca_compile::parsing::{ClassDef, Expression, parse_source_to_ast};
use rumoca_lab_codegen::{Host, generate, workspace};
use serde_json::{Value, json};
use std::path::PathBuf;

#[derive(Parser)]
#[command(about = "Compile Modelica interface and presentation models for the simulator")]
struct Args {
    /// Validate compilation and reject checked-in build products. Only updates the local asset cache.
    #[arg(long)]
    check: bool,
    /// Build the sound and sky assets needed when packaging RumPakStd.
    #[arg(long, conflicts_with_all = ["check", "entity"])]
    pack_assets: bool,
    /// Export the editable scenes and bake the installed worlds' navigation charts.
    #[arg(long, conflicts_with_all = ["check", "entity", "pack_assets"])]
    meshes_only: bool,
    /// Compile only the geometry projections consumed by offline world authoring tools.
    #[arg(long, conflicts_with_all = ["check", "entity", "pack_assets", "meshes_only"])]
    authoring_only: bool,
    /// Compile just the Modelica renderer for WebGPU into the selected output directory.
    #[arg(long, requires = "output", conflicts_with_all = ["entity", "pack_assets", "meshes_only", "authoring_only"])]
    renderer_only: bool,
    /// Generate the shared training viewer's controls, rendering and replay functions.
    #[arg(long, requires = "output", conflicts_with_all = ["check", "entity", "pack_assets", "meshes_only", "authoring_only", "renderer_only"])]
    training_only: bool,
    /// Build only the library controls and Modelica catalog needed for training.
    #[arg(long, conflicts_with_all = ["check", "entity", "pack_assets", "meshes_only", "authoring_only", "renderer_only", "training_only"])]
    training_catalog: bool,
    /// Parse JSON [file, source] pairs on stdin and export public reference headers.
    #[arg(long, exclusive = true)]
    reference: bool,
    /// Validate one entity’s Controls.mo and generate its deck only.
    #[arg(long)]
    entity: Option<String>,
    /// Destination for generated projections. With --training-only, this is the viewer directory.
    #[arg(long)]
    output: Option<PathBuf>,
}

fn main() -> Result<()> {
    let args = Args::parse();
    if args.reference {
        return reference();
    }
    if args.meshes_only {
        return rumoca_lab_codegen::meshes::export(&args.output.unwrap_or_else(workspace))
            .map(drop);
    }
    let host = if args.training_catalog {
        Host::TrainingCatalog
    } else if args.training_only {
        Host::Training
    } else if args.renderer_only {
        Host::WebGpu
    } else if args.authoring_only {
        Host::Authoring
    } else if args.pack_assets {
        Host::PackAssets
    } else if args.check || args.output.is_some() {
        Host::All
    } else {
        Host::Web
    };
    generate(
        host,
        args.output.unwrap_or_else(workspace),
        args.check,
        args.entity,
    )
}

// Project only public class headers. The browser uses the same AST fields for historical
// revisions parsed by the WASM compiler, without transporting equations or geometry.
fn header(definition: &ClassDef) -> Value {
    let components: Vec<_> = definition
        .components
        .values()
        .filter(|component| !component.is_protected)
        .map(|component| {
            json!({
                "name": component.name,
                "causality": component.causality,
                "variability": component.variability,
                "type_name": component.type_name,
                "dimensions": component.shape_expr.len(),
                "description": component.description,
            })
        })
        .collect();
    let annotation: Vec<_> = definition
        .annotation
        .iter()
        .filter(|expr| match expr {
            Expression::ClassModification { target, .. } => target.to_string() == "Documentation",
            Expression::FunctionCall { comp, .. } => comp.to_string() == "Documentation",
            _ => false,
        })
        .collect();
    json!({
        "name": definition.name,
        "class_type": definition.class_type,
        "partial": definition.partial,
        "description": definition.description,
        "location": definition.location,
        "annotation": annotation,
        "components": components,
        "classes": headers(definition.classes.values()),
    })
}

fn headers<'a>(classes: impl Iterator<Item = &'a ClassDef>) -> Vec<Value> {
    classes
        .filter(|class| !class.is_protected)
        .map(header)
        .collect()
}

fn reference() -> Result<()> {
    use std::io::{BufWriter, Write};
    let sources: Vec<(String, String)> = serde_json::from_reader(std::io::stdin().lock())?;
    let mut out = BufWriter::new(std::io::stdout().lock());
    for (path, source) in sources {
        let ast = parse_source_to_ast(&source, &path)?;
        let summary = json!({"within": ast.within, "classes": headers(ast.classes.values())});
        serde_json::to_writer(&mut out, &summary)?;
        writeln!(out)?;
    }
    Ok(out.flush()?)
}
