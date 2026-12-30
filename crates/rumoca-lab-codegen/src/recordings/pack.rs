//! Build one immutable set of takes for both the native and browser hosts.
use super::{alert, engine, names, speech::Speech};
use crate::{Outputs, models};
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Stdio},
};

const RECEIVER: &str = "crates/rumoca-lab/src/audio/receiver.rs";
const RADIO: &str = "crates/rumoca-lab/src/audio/radio.rs";
const TOOLS: &str = "packages/lab/authoring/speech";
const KERNELS: [(&str, &str); 3] = [
    ("Rumoca.Audio.RadioPitch", "radio_pitch"),
    ("Rumoca.Audio.RadioWindow", "radio_window"),
    ("Rumoca.Audio.RadioReceiver", "radio_receiver"),
];

fn compile(root: &Path, dir: &Path, kernels: &[String]) -> Result<PathBuf> {
    for ((_, file), code) in KERNELS.iter().zip(kernels) {
        let source = code
            .trim_start()
            .trim_start_matches("#![allow(dead_code, non_snake_case)]");
        fs::write(dir.join(format!("{file}.rs")), source)?;
    }
    let program = dir.join(format!("receiver{}", std::env::consts::EXE_SUFFIX));
    let compiler = std::env::var_os("RUSTC").unwrap_or_else(|| "rustc".into());
    let status = Command::new(compiler)
        .arg(root.join(RECEIVER))
        .args(["--edition=2024", "-O", "-o"])
        .arg(&program)
        .env("OUT_DIR", dir)
        .status()
        .context("building the Modelica radio filter requires rustc")?;
    ensure!(status.success(), "failed to build radio filter");
    Ok(program)
}

fn encode_bank(
    program: &Path,
    dest: &Path,
    voice: usize,
    events: &[&str],
    script: &Value,
    takes: &[PathBuf],
) -> Result<()> {
    let mut command = Command::new(program);
    command.arg(dest.with_extension("json"));
    command.arg((341 * (voice + 1) + 1).to_string());
    for (event, file) in events.iter().zip(takes) {
        let style = if script[event]["cheer"] == true {
            "cheer"
        } else {
            "plain"
        };
        command.arg(style).arg(file);
    }
    let mut child = command.stdout(Stdio::piped()).spawn()?;
    let result = Command::new("ffmpeg")
        .args([
            "-nostdin",
            "-y",
            "-loglevel",
            "error",
            "-f",
            "f32le",
            "-ar",
            "24000",
            "-ac",
            "1",
            "-i",
            "-",
            "-bitexact",
            "-c:a",
            "libopus",
            "-application",
            "audio",
            "-b:a",
            "48k",
        ])
        .arg(dest)
        .stdin(child.stdout.take().context("missing radio PCM")?)
        .status();
    let filter = child.wait()?;
    ensure!(
        result
            .context("encoding recordings requires FFmpeg with libopus")?
            .success()
            && filter.success(),
        "failed to filter or encode {}",
        dest.display()
    );
    Ok(())
}

fn produce(
    outputs: &Outputs,
    cache: &Path,
    dest: &Path,
    plan: &Value,
    kernels: &[String],
) -> Result<()> {
    let scratch = tempfile::tempdir_in(cache)?;
    let program = compile(&outputs.root, scratch.path(), kernels)?;
    let sources = cache.join("field");
    fs::create_dir_all(&sources)?;
    engine::build(&sources, dest)?;
    let speech = Speech::new(&outputs.root, cache, plan)?;
    for (group, paths) in [
        ("confirmations", speech.confirmations),
        ("alerts", speech.alerts),
    ] {
        for (i, path) in paths.iter().enumerate() {
            let row = &plan[group][i];
            let stem = row["clip"].as_str().context("invalid alert")?;
            let title = if group == "alerts" {
                row["text"].as_str()
            } else {
                None
            };
            alert::encode(path, &dest.join(format!("{stem}.opus")), title)?;
        }
    }
    let events = names(plan, "events")?;
    for (i, voice) in names(plan, "voices")?.iter().enumerate() {
        let file = dest.join(format!("com2-{}.opus", voice.replace('_', "-")));
        encode_bank(
            &program,
            &file,
            i,
            &events,
            &plan["scripts"][i],
            &speech.banks[i],
        )?;
    }
    Ok(())
}

fn revision(root: &Path, plan: &Value, kernels: &[String]) -> Result<String> {
    let mut hash = Sha256::new();
    hash.update(serde_json::to_vec(plan)?);
    for code in kernels {
        hash.update(code.as_bytes());
    }
    for file in [
        RECEIVER,
        RADIO,
        &format!("{TOOLS}/prepare.mjs"),
        &format!("{TOOLS}/package-lock.json"),
    ] {
        hash.update(fs::read(root.join(file))?);
    }
    for source in [
        include_str!("pack.rs"),
        include_str!("alert.rs"),
        include_str!("engine.rs"),
        include_str!("engine/codec.rs"),
        include_str!("speech.rs"),
    ] {
        hash.update(source);
    }
    Ok(format!("{:x}", hash.finalize()))
}

// Hash only the finished clips and cue tables. A missing or truncated cached
// product must be re-created before any host receives the set.
fn digest(dir: &Path, plan: &Value) -> Result<String> {
    let mut hash = Sha256::new();
    for path in super::assets(plan)? {
        let clip = dir.join(Path::new(&path).file_name().context("missing clip")?);
        let bytes = fs::read(clip)?;
        ensure!(bytes.starts_with(b"OggS"), "Invalid recording {path}");
        hash.update(bytes);
    }
    let events = names(plan, "events")?.len();
    for voice in names(plan, "voices")? {
        let file = dir.join(format!("com2-{}.json", voice.replace('_', "-")));
        let bytes = fs::read(file)?;
        super::cues(&bytes, events)?;
        hash.update(bytes);
    }
    Ok(format!("{:x}", hash.finalize()))
}

pub(super) fn prepare(session: &mut Session, outputs: &Outputs, plan: &Value) -> Result<PathBuf> {
    let kernels = KERNELS
        .iter()
        .map(|(name, _)| models::compile(session, name, "rust-ode"))
        .collect::<Result<Vec<_>>>()?;
    let cache = outputs.root.join("target/lab-recordings");
    fs::create_dir_all(&cache)?;
    let cache = cache.canonicalize()?;
    let dest = cache.join(revision(&outputs.root, plan, &kernels)?);
    // Cargo can start both hosts at once. Only publish a complete pack.
    let lock = fs::OpenOptions::new()
        .write(true)
        .create(true)
        .truncate(false)
        .open(cache.join("build.lock"))?;
    lock.lock()?;
    if let Ok(expected) = fs::read_to_string(dest.join("digest"))
        && digest(&dest, plan).is_ok_and(|current| current == expected)
    {
        return Ok(dest);
    }
    let scratch = tempfile::tempdir_in(&cache)?;
    produce(outputs, &cache, scratch.path(), plan, &kernels)?;
    fs::write(scratch.path().join("digest"), digest(scratch.path(), plan)?)?;
    let previous = tempfile::tempdir_in(&cache)?;
    if dest.exists() {
        fs::rename(&dest, previous.path().join("obsolete"))?;
    }
    fs::rename(scratch.path(), &dest)?;
    Ok(dest)
}
