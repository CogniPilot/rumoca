//! Cache raw local inferences by utterance before applying the receiver or alert EQ.
use super::names;
use anyhow::{Context, Result, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::Command,
    thread,
};

const SPEECH: &str = "packages/lab/authoring/speech";

pub(super) struct Speech {
    pub(super) banks: Vec<Vec<PathBuf>>,
    pub(super) alerts: Vec<PathBuf>,
    pub(super) confirmations: Vec<PathBuf>,
    missing: BTreeMap<String, Value>,
    directory: PathBuf,
}

fn toolchain(root: &Path, cache: &Path) -> Result<PathBuf> {
    let manifest = fs::read(root.join("package-lock.json"))?;
    let dir = cache.join(format!(
        "npm-{}-{}-{:x}",
        std::env::consts::OS,
        std::env::consts::ARCH,
        Sha256::digest(&manifest)
    ));
    if !dir.join("installed").exists() {
        let stage = tempfile::tempdir_in(cache)?;
        fs::copy(root.join("package.json"), stage.path().join("package.json"))?;
        fs::write(stage.path().join("package-lock.json"), manifest)?;
        let exe = if cfg!(windows) { "npm.cmd" } else { "npm" };
        let status = Command::new(exe)
            .args(["ci", "--ignore-scripts", "--no-fund", "--no-audit"])
            .current_dir(stage.path())
            .status()
            .context("installing the pinned speech model requires npm")?;
        ensure!(status.success(), "could not install the speech toolchain");
        fs::write(stage.path().join("installed"), b"ok")?;
        fs::rename(stage.path(), &dir)?;
    }
    Ok(dir)
}

fn take_digest(path: &Path) -> Result<String> {
    let bytes = fs::read(path)?;
    let valid = if path.extension().is_some_and(|e| e == "wav") {
        bytes.len() > 44 && bytes.starts_with(b"RIFF") && &bytes[8..12] == b"WAVE"
    } else {
        !bytes.is_empty() && bytes.len().is_multiple_of(4)
    };
    ensure!(valid, "invalid speech take {}", path.display());
    Ok(format!("{:x}", Sha256::digest(bytes)))
}

fn cached(path: &Path) -> bool {
    fs::read_to_string(path.with_added_extension("sha256"))
        .is_ok_and(|digest| take_digest(path).is_ok_and(|actual| actual == digest))
}

fn record(script: &Path, tools: &Path, directory: &Path, jobs: &[(&String, &Value)]) -> Result<()> {
    let scratch = tempfile::tempdir_in(directory)?;
    let dir = scratch.path();
    let rows = jobs.iter().map(|(_, row)| row).collect::<Vec<_>>();
    fs::write(dir.join("takes.json"), serde_json::to_vec(&rows)?)?;
    let status = Command::new("node")
        .arg(script)
        .arg(dir)
        .arg("--record")
        .arg(tools)
        .status()
        .context("recording speech requires Node.js")?;
    ensure!(status.success(), "could not synthesize pilot speech");
    for (file, _) in jobs {
        let source = dir.join(file);
        let digest = take_digest(&source)?;
        let dest = directory.join(file);
        fs::rename(&source, &dest)?;
        fs::write(dest.with_added_extension("sha256"), digest)?;
    }
    Ok(())
}

impl Speech {
    pub(super) fn new(root: &Path, cache: &Path, plan: &Value) -> Result<Self> {
        let tools = root.join(SPEECH);
        let script = tools.join("prepare.mjs");
        let revision = Sha256::new()
            .chain_update(fs::read(&script)?)
            .chain_update(fs::read(tools.join("package-lock.json"))?)
            .finalize();
        let directory = cache.join("voice").join(format!("{revision:x}"));
        let mut speech = Self {
            directory,
            missing: BTreeMap::new(),
            banks: vec![],
            alerts: vec![],
            confirmations: vec![],
        };
        let events = names(plan, "events")?;
        for (i, voice) in names(plan, "voices")?.into_iter().enumerate() {
            let lines = events
                .iter()
                .map(|event| speech.take(&plan["scripts"][i][event], voice, "pcm"))
                .collect::<Result<_>>()?;
            speech.banks.push(lines);
        }
        speech.alerts = speech.clips(&plan["alerts"], "wav")?;
        speech.confirmations = speech.clips(&plan["confirmations"], "pcm")?;
        if !speech.missing.is_empty() {
            speech.prepare(&script, &toolchain(&tools, cache)?)?;
        }
        Ok(speech)
    }

    fn clips(&mut self, rows: &Value, format: &str) -> Result<Vec<PathBuf>> {
        rows.as_array()
            .context("missing alerts")?
            .iter()
            .map(|row| self.take(row, row["voice"].as_str().context("missing voice")?, format))
            .collect()
    }

    fn take(&mut self, row: &Value, voice: &str, format: &str) -> Result<PathBuf> {
        let text = row["text"].as_str().context("missing text")?;
        let speed = row["speed"].as_f64().context("missing speed")?;
        ensure!(
            speed > 0.
                && !text.is_empty()
                && !text.contains('\0')
                && voice
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_'),
            "invalid utterance"
        );
        let key = Sha256::digest(format!("{text}\0{voice}\0{speed}"));
        let file = format!("{key:x}.{format}");
        let path = self.directory.join(&file);
        if !cached(&path) {
            let job = json!({"file": file,"text": text,"voice": voice,"speed": speed});
            self.missing.insert(file, job);
        }
        Ok(path)
    }

    fn prepare(&self, script: &Path, tools: &Path) -> Result<()> {
        fs::create_dir_all(&self.directory)?;
        let jobs = self.missing.iter().collect::<Vec<_>>();
        eprintln!(
            "Preparing {} speech clips for RumPakStd. The first build downloads Kokoro and can take several minutes.",
            jobs.len()
        );
        // Provision and verify the model once before the parallel, local passes.
        record(script, tools, &self.directory, &jobs[..1])?;
        let threads = thread::available_parallelism()
            .map_or(1, usize::from)
            .min(4);
        thread::scope(|scope| {
            let mut handles = vec![];
            for chunk in jobs[1..].chunks(jobs.len().div_ceil(threads)) {
                handles.push(scope.spawn(|| record(script, tools, &self.directory, chunk)));
            }
            for handle in handles {
                handle
                    .join()
                    .map_err(|_| anyhow::anyhow!("speech worker panicked"))??;
            }
            Ok(())
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn truncated_or_modified_takes_are_synthesized_again() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let file = dir.path().join("voice.pcm");
        fs::write(&file, [0; 8])?;
        assert!(!cached(&file));
        fs::write(file.with_added_extension("sha256"), take_digest(&file)?)?;
        assert!(cached(&file));
        fs::write(&file, [1; 8])?;
        assert!(!cached(&file));
        fs::write(&file, [0; 7])?;
        assert!(take_digest(&file).is_err());
        assert!(!cached(&file));
        Ok(())
    }
}
