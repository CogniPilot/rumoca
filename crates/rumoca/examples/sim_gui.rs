//! Render the shared simulator interface without loading a world or the MSL.
//! Run `cargo sim-gui --check` to check for drift.

use anyhow::{Context, Result, ensure};
use clap::Parser;
use rumoca_compile::{Session, codegen::render_flat_template_with_name};
use std::fs;
use std::path::{Path, PathBuf};

const PACK: &str = "modelica/packs/RumPakStd";
const VIEWER: &str = "packages/sim/viewer";
const BEVY: &str = "crates/rumoca-bevy/src";

#[derive(Parser)]
#[command(about = "Generate the simulator GUI from Rumoca.GUI and entity controls")]
struct Args {
    /// Compare against the checkout without writing files.
    #[arg(long)]
    check: bool,
    /// Generate only this entity's Controls.mo panel, for example Rdd2.
    #[arg(long)]
    entity: Option<String>,
}

struct Projection {
    model: String,
    template: &'static str,
    output: String,
}

fn shared() -> Vec<Projection> {
    [
        (
            "Default",
            "actions.json",
            format!("{VIEWER}/gui-actions.json"),
        ),
        ("Default", "actions.rs", format!("{BEVY}/hud/ids.rs")),
        (
            "DisplayOptions",
            "actions.json",
            format!("{VIEWER}/gui-display.json"),
        ),
        (
            "Launcher",
            "launcher.mjs",
            format!("{VIEWER}/gui-launcher.mjs"),
        ),
        (
            "Launcher",
            "launcher.rs",
            format!("{BEVY}/desktop/launch/menu/generated.rs"),
        ),
    ]
    .into_iter()
    .map(|(model, template, output)| Projection {
        model: format!("Rumoca.GUI.{model}"),
        template,
        output,
    })
    .collect()
}

fn load(session: &mut Session, path: &Path) -> Result<()> {
    let source = fs::read_to_string(path).with_context(|| path.display().to_string())?;
    session.add_document(&path.to_string_lossy(), &source)
}

fn panels(root: &Path, session: &mut Session, filter: Option<&str>) -> Result<Vec<Projection>> {
    let mut panels = Vec::new();
    for entry in fs::read_dir(root.join(PACK).join("Entities"))? {
        let path = entry?.path();
        let file = path.join("Controls.mo");
        if !file.is_file() {
            continue;
        }
        let entity = path
            .file_name()
            .and_then(|s| s.to_str())
            .context("Invalid entity directory")?;
        if filter.is_some_and(|name| !name.eq_ignore_ascii_case(entity)) {
            continue;
        }
        load(session, &file)?;
        panels.push(Projection {
            model: format!("RumPakStd.Entities.{entity}.Controls"),
            template: "controls.json",
            output: format!("{VIEWER}/gui-{}.json", entity.to_ascii_lowercase()),
        });
    }
    ensure!(
        !panels.is_empty(),
        "No Controls.mo found for {}",
        filter.unwrap_or("any entity")
    );
    panels.sort_by(|a, b| a.output.cmp(&b.output));
    Ok(panels)
}

fn render(root: &Path, session: &mut Session, panel: &Projection) -> Result<String> {
    let path = root.join(format!("packages/sim/gui-{}.jinja", panel.template));
    let template = fs::read_to_string(&path).with_context(|| path.display().to_string())?;
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(&panel.model)
        .map_err(anyhow::Error::msg)?;
    let rendered = render_flat_template_with_name(&flat, &template, &panel.model)?;
    if panel.output.ends_with(".json") {
        serde_json::from_str::<serde_json::Value>(&rendered).context("Invalid generated JSON")?;
    }
    Ok(rendered)
}

fn main() -> Result<()> {
    let args = Args::parse();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut session = Session::default();
    load(&mut session, &root.join("modelica/Rumoca/GUI.mo"))?;
    load(&mut session, &root.join(PACK).join("GUI.mo"))?;
    let mut targets = panels(&root, &mut session, args.entity.as_deref())?;
    if args.entity.is_none() {
        targets.extend(shared());
    }
    let mut changes = Vec::new();
    for target in &targets {
        let rendered = render(&root, &mut session, target).with_context(|| target.model.clone())?;
        let output = root.join(&target.output);
        if fs::read_to_string(&output).ok().as_ref() != Some(&rendered) {
            println!("{} -> {}", target.model, target.output);
            changes.push((output, rendered));
        }
    }
    ensure!(
        !args.check || changes.is_empty(),
        "Stale GUI files. Rerun without --check to regenerate."
    );
    for (path, rendered) in &changes {
        fs::write(path, rendered)?;
    }
    println!(
        "Checked {} GUI files, updated {}",
        targets.len(),
        changes.len()
    );
    Ok(())
}
