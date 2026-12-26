use super::{Results, compare, executable, median_ns, numbers, output};
use anyhow::{Context, Result, ensure};
use serde::Serialize;
use std::{fs, path::Path, process::Command};

const MODEL: &str = "Rumoca.Astronomy.Type2StateQuery";
const PREFIX: &str = "Rumoca_Astronomy_Type2StateQuery";

#[derive(Serialize)]
pub(super) struct Timings {
    pub(super) query_ns: f64,
    pub(super) preload_us: f64,
    pub(super) query_including_amortized_preload_ns: f64,
    rumoca_version: String,
    max_position_error_m: f64,
    max_velocity_error_m_s: f64,
}

pub(super) fn run(
    root: &Path,
    dir: &Path,
    msl: Option<&Path>,
    rumoca: &Path,
    records: &str,
    reference: &Results,
) -> Result<Timings> {
    let mut compiler = Command::new(executable(rumoca)?);
    let rumoca_version = output(Command::new(executable(rumoca)?).arg("--version"))?;
    compiler
        .arg("compile")
        .arg(root.join("modelica/Rumoca/Astronomy/Type2StateQuery.mo"))
        .args(["--model", MODEL, "--target", "c-ode", "--source-root"])
        .arg(root.join("modelica"));
    if let Some(msl) = msl {
        compiler.arg("--source-root").arg(msl);
    }
    output(compiler.arg("--output").arg(dir.join("native")))?;
    let native = dir.join("native");
    let program = build_driver(root, &native)?;
    let data = native.join("records.txt");
    fs::write(&data, records)?;
    let result = Results::parse(&output(Command::new(program).arg(data))?)?;
    let errors = compare(&result, reference)?;
    let [preload] = records
        .lines()
        .map(|line| line.rsplit('|').next().unwrap_or(line).trim())
        .find_map(|line| line.strip_prefix("preload "))
        .map(|line| numbers(line.split_whitespace()))
        .context("Missing Modelica record preload timing")??;
    ensure!(preload > 0., "Nonpositive preload time");
    let query_ns = median_ns(result.cached)?;
    Ok(Timings {
        query_ns,
        preload_us: preload * 1e6,
        query_including_amortized_preload_ns: query_ns + preload * 1e9 / super::QUERY_COUNT as f64,
        rumoca_version: rumoca_version.trim().to_owned(),
        max_position_error_m: errors[0],
        max_velocity_error_m_s: errors[1],
    })
}

fn build_driver(root: &Path, dir: &Path) -> Result<std::path::PathBuf> {
    let object = dir.join("query.o");
    output(
        Command::new("cc")
            .args(["-O3", "-march=native", "-c"])
            .arg(dir.join(format!("{PREFIX}_ode.c")))
            .arg("-o")
            .arg(&object),
    )?;
    let header = fs::read_to_string(dir.join(format!("{PREFIX}_ode.h")))?;
    let p_len = layout_size(&header, "_P_LEN")?;
    let y_len = layout_size(&header, "_Y_LEN")?;
    fs::write(
        dir.join("layout.rs"),
        format!("const P_LEN: usize = {p_len};\nconst Y_LEN: usize = {y_len};\n"),
    )?;
    let source = dir.join("native_query.rs");
    fs::copy(root.join(super::FIXTURE).join("native_query.rs"), &source)?;
    let program = dir.join(format!("native_query{}", std::env::consts::EXE_SUFFIX));
    output(
        Command::new("rustc")
            .args(["--edition=2024", "-C", "opt-level=3"])
            .arg("-C")
            .arg(format!("link-arg={}", object.display()))
            .arg(source)
            .arg("-o")
            .arg(&program),
    )?;
    Ok(program)
}

fn layout_size(header: &str, suffix: &str) -> Result<usize> {
    let value = header
        .lines()
        .filter_map(|line| line.trim().split_once('='))
        .find(|(name, _)| name.trim().ends_with(suffix))
        .with_context(|| format!("Missing {suffix} in generated Rumoca header"))?
        .1;
    let size = value.trim().trim_end_matches(',').parse()?;
    ensure!(size > 0, "Empty generated Rumoca layout {suffix}");
    Ok(size)
}
