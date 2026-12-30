//! Build the pinned MicroDuck CPU fixture and run the paired native replay.

#[cfg(all(test, target_os = "linux"))]
mod tests;

use anyhow::{Context, Result, ensure};
use clap::Args as ClapArgs;
use quick_xml::{Reader, events::Event};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs::{self, File},
    path::{Path, PathBuf},
    process::Command,
};

const HEADERS: &str = "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers";
const PAIRS: usize = 12;
const FIXTURE: &str = "native-fixture.bin";
const GENERATED: &str = "generated/WalkingBench_EulerProbe";

#[derive(ClapArgs, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    compiler: PathBuf,
    /// Directory containing the MuJoCo 4.1.0 native library and headers.
    mujoco: PathBuf,
    output: PathBuf,
    #[arg(long)]
    core: Option<usize>,
    #[arg(long)]
    baseline: Option<PathBuf>,
}

fn checked(command: &mut Command) -> Result<()> {
    let status = command
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(status.success(), "{command:?} exited with {status}");
    Ok(())
}

fn stage(root: &Path, fixture: &Path, out: &Path, revision: &str) -> Result<()> {
    checked(
        Command::new("sha256sum")
            .args(["--check", "SHA256SUMS"])
            .current_dir(fixture),
    )?;
    let archive = tempfile::NamedTempFile::new_in(out)?;
    checked(
        Command::new("git")
            .current_dir(root)
            .args(["archive", revision, "modelica/Rumoca", HEADERS])
            .stdout(archive.reopen()?),
    )?;
    checked(
        Command::new("tar")
            .args(["-xf"])
            .arg(archive.path())
            .current_dir(out),
    )?;
    checked(
        Command::new("patch")
            .args(["--batch", "-p1"])
            .current_dir(out)
            .stdin(File::open(fixture.join("library.patch"))?)
            .stdout(File::create(out.join("overlay.log"))?),
    )
}

fn replay_header(xml: &str) -> Result<String> {
    let mut reader = Reader::from_str(xml);
    let mut token = None;
    let mut refs = BTreeMap::new();
    let names = ["q", "v", "warm", "effort", "result"];
    let mut in_variables = false;
    loop {
        match reader.read_event()? {
            Event::Start(element) if element.name().as_ref() == b"ModelVariables" => {
                in_variables = true
            }
            Event::End(element) if element.name().as_ref() == b"ModelVariables" => {
                in_variables = false
            }
            Event::Start(element) if element.name().as_ref() == b"fmiModelDescription" => {
                let attribute = element
                    .try_get_attribute("instantiationToken")?
                    .context("FMI instantiation token missing")?;
                token = Some(serde_json::to_string(&*attribute.unescape_value()?)?);
            }
            Event::Start(element) | Event::Empty(element) if in_variables => {
                let Some(name) = element.try_get_attribute("name")? else {
                    continue;
                };
                let name = name.unescape_value()?;
                if names.contains(&name.as_ref()) {
                    let value = element
                        .try_get_attribute("valueReference")?
                        .context("FMI value reference missing")?;
                    let value: u32 = value.unescape_value()?.parse()?;
                    ensure!(
                        refs.insert(name.into_owned(), value).is_none(),
                        "duplicate FMI variable"
                    );
                }
            }
            Event::Eof => break,
            _ => {}
        }
    }
    let token = token.context("FMI instantiation token missing")?;
    let mut header = format!("static const char model_token[] = {token};\n");
    for name in names {
        let value = refs
            .get(name)
            .with_context(|| format!("missing FMI variable {name}"))?;
        header.push_str(&format!("enum {{ vr_{name} = {value} }};\n"));
    }
    Ok(header)
}

fn build(fixture: &Path, out: &Path, compiler: &Path, mujoco: &Path) -> Result<()> {
    let work = out.join("rumoca");
    fs::create_dir_all(work.join("run"))?;
    for name in ["WalkingBench.mo", FIXTURE] {
        fs::copy(fixture.join(name), work.join(name))?;
    }
    logged(
        Command::new(compiler)
            .current_dir(&work)
            .args([
                "compile",
                "WalkingBench.mo",
                "--model",
                "WalkingBench.EulerProbe",
                "--source-root",
            ])
            .arg(out.join("modelica/Rumoca"))
            .args(["--target", "fmi3", "--output", "generated", "--verbose"]),
        &work.join("export.log"),
    )?;
    let xml = fs::read_to_string(work.join(GENERATED).join("modelDescription.xml"))?;
    fs::write(work.join("run/replay-refs.h"), replay_header(&xml)?)?;
    compile_replay(fixture, out, mujoco, "replay-fmi.c", "replay", false)?;
    compile_replay(fixture, out, mujoco, "walk-pair.c", "pair", true)
}

fn compile_replay(
    fixture: &Path,
    out: &Path,
    mujoco: &Path,
    input: &str,
    name: &str,
    paired: bool,
) -> Result<()> {
    let work = out.join("rumoca");
    let sources = work.join(GENERATED).join("sources");
    let mut command = Command::new("clang");
    command
        .args([
            "-std=c11",
            "-O3",
            "-mavx",
            "-fomit-frame-pointer",
            "-fno-math-errno",
            "-ffp-contract=off",
            "-flto=thin",
            "--ld-path=ld.lld",
            "-DRMC_WALK_PACKED_OUTPUT",
        ])
        .arg("-I")
        .arg(out.join(HEADERS))
        .arg("-I")
        .arg(&sources)
        .arg("-I")
        .arg(work.join("run"))
        .arg(fixture.join(input));
    for name in [
        "model",
        "rmc_rows",
        "rmc_isolators",
        "rmc_functions",
        "rmc_assign",
        "rmc_jacobian",
    ] {
        command.arg(sources.join(format!("{name}.c")));
    }
    if paired {
        command
            .arg("-I")
            .arg(mujoco.join("include"))
            .arg(mujoco.join("libmujoco.so.4.1.0"))
            .arg(format!("-Wl,-rpath,{}", mujoco.display()));
    }
    command.args(["-lm", "-o"]).arg(work.join("run").join(name));
    logged(&mut command, &out.join(format!("{name}-build.log")))
}

fn logged(command: &mut Command, path: &Path) -> Result<()> {
    let log = File::create(path)?;
    checked(command.stdout(log.try_clone()?).stderr(log))
        .with_context(|| format!("see {}", path.display()))
}

fn measure(fixture: &Path, out: &Path, core: usize) -> Result<Value> {
    let core = core.to_string();
    let run = out.join("rumoca/run");
    let pinned = |program| {
        let mut command = Command::new("taskset");
        command.args(["-c", &core, program]).current_dir(&run);
        command
    };
    fs::copy(fixture.join(FIXTURE), run.join(FIXTURE))?;
    checked(
        pinned("./replay")
            .arg("0")
            .stdout(File::create(run.join("walking-trace.bin"))?)
            .stderr(File::create(run.join("trace.log"))?),
    )?;
    let trace = check_trace(&run)?;
    let replay = |free| {
        let prefix = if free { "free-" } else { "" };
        let path = out.join(format!("{prefix}same-process.tsv"));
        let mut replay = pinned("./pair");
        replay
            .arg(fixture.join("walking-collisions.xml"))
            .args([PAIRS.to_string(), "60".to_owned()]);
        if free {
            replay.arg("--free");
        }
        checked(
            replay
                .stdout(File::create(&path)?)
                .stderr(File::create(out.join(format!("{prefix}pair.log")))?),
        )?;
        paired_ratios(&fs::read_to_string(path)?)
    };
    Ok(json!({
        "trace": trace,
        "same_process_vs_mujoco": replay(false)?,
        "free_motion_same_process_vs_mujoco": replay(true)?,
    }))
}

fn cells(bytes: &[u8]) -> impl Iterator<Item = f64> + '_ {
    bytes
        .as_chunks::<8>()
        .0
        .iter()
        .copied()
        .map(f64::from_le_bytes)
}

fn check_trace(run: &Path) -> Result<Value> {
    use sha2::{Digest, Sha256};

    let trace = fs::read(run.join("walking-trace.bin"))?;
    let fixture = fs::read(run.join(FIXTURE))?;
    let expected_len = 64 * 41 * 8;
    ensure!(fixture.len() >= expected_len, "truncated fixture");
    ensure!(
        trace.len() == 64 * 24 * 62 * 8,
        "unexpected walking trace size"
    );
    ensure!(
        fs::read_to_string(run.join("trace.log"))? == "Unconverged steps: 0 of 1536\n",
        "walking replay did not converge on every step"
    );
    let mut counts = [0; 6];
    let mut errors = [0_f64; 2];
    let mut reference = cells(&fixture[fixture.len() - expected_len..]);
    for (tick, record) in trace.as_chunks::<{ 62 * 8 }>().0.iter().enumerate() {
        let mut row = cells(record);
        let count = row.next().context("contact count missing")?;
        ensure!(
            (0.0..=5.0).contains(&count) && count.fract() == 0.,
            "unexpected contact count"
        );
        counts[count as usize] += 1;
        if tick % 24 == 23 {
            for (index, (observed, expected)) in row.take(41).zip(reference.by_ref()).enumerate() {
                ensure!(
                    observed.is_finite() && expected.is_finite(),
                    "nonfinite final state"
                );
                let error = &mut errors[usize::from(index >= 21)];
                *error = error.max((observed - expected).abs());
            }
        }
    }
    ensure!(
        counts == [78, 396, 546, 151, 361, 4],
        "unexpected contact histogram {counts:?}"
    );
    ensure!(
        errors.iter().all(|error| *error <= 1e-12),
        "walking trace diverged: {errors:?}"
    );
    Ok(json!({
        "steps": 64 * 24,
        "contact_counts": counts.into_iter().enumerate().collect::<BTreeMap<_, _>>(),
        "max_final_position_error": errors[0],
        "max_final_velocity_error": errors[1],
        "sha256": format!("{:x}", Sha256::digest(trace)),
    }))
}

fn paired_ratios(tsv: &str) -> Result<Value> {
    let mut lines = tsv.lines();
    ensure!(
        lines.next() == Some("trial\tnative_wall_us\trumoca_wall_us\tnative_cpu_us\trumoca_cpu_us"),
        "unexpected timing header"
    );
    let mut wall = Vec::new();
    let mut cpu = Vec::new();
    for (index, line) in lines.enumerate() {
        let mut columns = line.split('\t');
        ensure!(
            columns.next().context("missing trial")?.parse::<usize>()? == index + 1,
            "unexpected trial"
        );
        let values = columns
            .map(str::parse::<f64>)
            .collect::<Result<Vec<_>, _>>()?;
        ensure!(
            values.len() == 4 && values.iter().all(|x| x.is_finite() && *x > 0.),
            "invalid paired timing"
        );
        wall.push(values[1] / values[0]);
        cpu.push(values[3] / values[2]);
    }
    ensure!(cpu.len() == PAIRS, "expected {PAIRS} CPU timing pairs");
    Ok(json!({"wall": describe(wall)?, "cpu": describe(cpu)?}))
}

fn describe(mut ratios: Vec<f64>) -> Result<Value> {
    ensure!(!ratios.is_empty(), "missing paired timings");
    ratios.sort_by(f64::total_cmp);
    let count = ratios.len();
    Ok(json!({
        "pairs": count,
        "median_rumoca_over_reference": (ratios[(count - 1) / 2] + ratios[count / 2]) * 0.5,
        "rumoca_wins": ratios.iter().filter(|ratio| **ratio < 1.).count(),
        "min_ratio": ratios[0],
        "max_ratio": ratios[count - 1],
    }))
}

pub(crate) fn historical(root: &Path) -> Result<()> {
    let results = root.join("examples/benchmarks/microduck_cpu/results");
    let mut samples = BTreeMap::new();
    for (label, suffix) in [
        ("wall_us_per_step", "us"),
        ("whole_process_cycles", "cycles"),
        ("whole_process_instructions", "instructions"),
    ] {
        let mut ratios = Vec::new();
        for name in ["separate-core-9.tsv", "separate-core-13.tsv"] {
            append_historical_ratios(
                &fs::read_to_string(results.join(name))?,
                suffix,
                &mut ratios,
            )?;
        }
        samples.insert(label, describe(ratios)?);
    }
    let same = paired_ratios(&fs::read_to_string(
        results.join("same-process-core-11.tsv"),
    )?)?;
    println!(
        "{}",
        serde_json::to_string_pretty(&json!({
            "separate_processes_vs_mujoco": samples, "same_process_vs_mujoco": same,
        }))?
    );
    Ok(())
}

fn append_historical_ratios(tsv: &str, suffix: &str, ratios: &mut Vec<f64>) -> Result<()> {
    let mut rows = tsv.lines();
    let header = rows.next().context("missing historical timing header")?;
    let column = |prefix| {
        let name = format!("{prefix}_{suffix}");
        header
            .split('\t')
            .position(|field| field == name)
            .with_context(|| format!("missing timing column {name}"))
    };
    let current = column("cpu-private-factors")?;
    let native = column("native")?;
    for row in rows {
        let parse = |index| -> Result<f64> {
            let value: f64 = row
                .split('\t')
                .nth(index)
                .context("missing historical timing value")?
                .parse()?;
            ensure!(value.is_finite() && value > 0., "invalid historical timing");
            Ok(value)
        };
        ratios.push(parse(current)? / parse(native)?);
    }
    Ok(())
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let compiler = args.compiler.canonicalize()?;
    let mujoco = args.mujoco.canonicalize()?;
    let fixture = root.join("examples/benchmarks/microduck_cpu/fixture");
    let pin = fs::read_to_string(fixture.join("library.rev"))?;
    let revision = pin.trim();
    ensure!(
        revision.len() == 40 && revision.bytes().all(|b| b.is_ascii_hexdigit()),
        "expected a full Git commit in fixture/library.rev"
    );
    let core = match args.core {
        Some(core) => core,
        None => super::first_allowed_core()?,
    };
    fs::create_dir(&args.output)?;
    let out = args.output.canonicalize()?;
    stage(root, &fixture, &out, revision)?;
    let mut manifest = File::create(out.join("manifest.txt"))?;
    use std::io::Write;
    writeln!(
        manifest,
        "Checkout {}\nModelica revision {revision}\nCPU core {core}",
        super::git(root, &["rev-parse", "HEAD"])?
    )?;
    checked(
        Command::new(&compiler)
            .arg("--version")
            .stdout(manifest.try_clone()?),
    )?;
    checked(Command::new("lscpu").stdout(manifest.try_clone()?))?;
    checked(
        Command::new("sha256sum")
            .arg(&compiler)
            .arg(mujoco.join("libmujoco.so.4.1.0"))
            .stdout(manifest),
    )?;
    build(&fixture, &out, &compiler, &mujoco)?;
    let report = measure(&fixture, &out, core)?;
    fs::write(
        out.join("summary.json"),
        serde_json::to_string_pretty(&report)? + "\n",
    )?;
    super::microduck_speed::check(
        super::microduck_speed::Backend::Cpu,
        &out,
        args.baseline.as_deref(),
    )
}
