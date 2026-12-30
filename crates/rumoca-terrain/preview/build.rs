//! Build the same Modelica coverage model for the split policy and fragment pass.
use std::{env, fs, path::PathBuf, process::Command};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let root = "../../../modelica/Rumoca/Rendering";
    let policy = format!("{root}/TerrainRefinement.mo");
    let mask = format!("{root}/LevelOfDetail.mo");
    for file in [&mask, &policy] {
        println!("cargo:rerun-if-changed={file}");
    }
    println!("cargo:rerun-if-env-changed=RUMOCA");
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let compiler = env::var_os("RUMOCA").unwrap_or_else(|| "rumoca".into());
    let status = Command::new(compiler)
        .args([
            "compile",
            &policy,
            "--source-root",
            &mask,
            "-m",
            "Rumoca.Rendering.TerrainRefinement",
            "--target",
            "rust-ode",
            "-o",
        ])
        .arg(&out)
        .status()?;
    if !status.success() {
        return Err("Failed to compile the Modelica terrain split policy".into());
    }
    let code = fs::read_to_string(out.join("Rumoca_Rendering_TerrainRefinement_ode.rs"))?;
    let kernel = code
        .trim_start()
        .strip_prefix("#![allow(dead_code, non_snake_case)]")
        .unwrap_or(&code);
    fs::write(out.join("kernel.rs"), kernel)?;
    Ok(())
}
