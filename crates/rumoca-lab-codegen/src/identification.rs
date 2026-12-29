//! Share the compute identification target and typed Rust function printer
//! with the workstation benchmark.
use crate::{Outputs, models::compile};
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::{fmt::Write, fs};

const CALLS: &[(&str, &str)] = &[
    ("InitializeFit", "initialize_fit"),
    ("WorkloadFeatures", "workload_features"),
    ("MapFeatures", "map_features"),
    ("Features", "resource_features"),
    ("FitStep", "fit_step"),
    ("PredictStep", "predict_step"),
    ("Probe", "chain_probe"),
];
const DEST: &str = "crates/rumoca-lab/src/timing/generated";

pub(crate) fn render(outputs: &Outputs) -> Result<()> {
    let root = &outputs.root;
    let source = root.join("modelica/Rumoca/Compute/Identification");
    let mut session = Session::default();
    for name in [
        "initialize",
        "basis",
        "fitTransferLink",
        "workloadBasis",
        "encodeMapFeatures",
        "observe",
        "predict",
        "chain",
    ]
    .into_iter()
    .chain(CALLS.iter().map(|&(name, _)| name))
    {
        let path = source.join(format!("{name}.mo"));
        session.add_document(&path.to_string_lossy(), &fs::read_to_string(&path)?)?;
    }

    let target = tempfile::tempdir()?;
    let functions = root.join("examples/benchmarks/compute_identification/functions");
    for file in ["target.toml", "model_ode.rs.jinja"] {
        fs::copy(functions.join(file), target.path().join(file))?;
    }
    fs::copy(
        root.join("crates/rumoca-phase-codegen/src/templates/rust-ode/typed_owners.rs.jinja"),
        target.path().join("typed_owners.rs.jinja"),
    )?;
    let target_path = target
        .path()
        .to_str()
        .context("Non-Unicode compute target")?;
    let mut modules = String::new();
    for &(name, module) in CALLS {
        let model = format!("Rumoca.Compute.Identification.{name}");
        let rendered = compile(&mut session, &model, target_path)?;
        outputs.write(&format!("{DEST}/{module}.rs"), rendered)?;
        writeln!(modules, "mod {module};")?;
    }
    outputs.write(&format!("{DEST}/mod.rs"), modules)
}

pub(crate) fn shader(outputs: &Outputs) -> Result<()> {
    let root = &outputs.root;
    let mut session = Session::default();
    for name in ["Probe", "chain"] {
        let path = root.join(format!("modelica/Rumoca/Compute/Identification/{name}.mo"));
        session.add_document(&path.to_string_lossy(), &fs::read_to_string(&path)?)?;
    }
    // The checked Solve IR owner printer is shared with the WGSL ODE target.
    let target = tempfile::tempdir()?;
    let source = root.join("crates/rumoca-lab-codegen/targets/compute-probe");
    for name in ["target.toml", "probe.wgsl.jinja"] {
        fs::copy(source.join(name), target.path().join(name))?;
    }
    let printer = "crates/rumoca-phase-codegen/src/templates/wgsl-ode/typed_functions.jinja";
    fs::copy(
        root.join(printer),
        target.path().join("typed_functions.jinja"),
    )?;
    let target_path = target.path().to_str().context("Non-Unicode probe target")?;
    let code = compile(
        &mut session,
        "Rumoca.Compute.Identification.Probe",
        target_path,
    )?;
    let dir = crate::models::SHADERS_DIR;
    outputs.write(&format!("{dir}/compute-probe.wgsl"), code)?;
    let template = fs::read_to_string(source.join("matrix.wgsl.jinja"))?;
    let mut env = minijinja::Environment::new();
    env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
    if outputs.includes(crate::Host::Bevy) {
        let native = fs::read_to_string(source.join("probe.wgsl.jinja"))?;
        let shader = env.render_str(&native, minijinja::context!(native_double => true))?;
        // Top-level WGSL files are published as browser assets.
        outputs.write(&format!("{dir}/native/compute-probe-64.wgsl"), shader)?;
    }
    for precision in [16, 32] {
        let shader = env.render_str(&template, minijinja::context!(precision))?;
        outputs.write(&format!("{dir}/compute-matrix-{precision}.wgsl"), shader)?;
    }
    Ok(())
}
