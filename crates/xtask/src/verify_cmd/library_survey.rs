//! The OpenModelica nightly roster is independent of Rumoca's MSL baseline.
//! Resolve targets before any compilation and keep even absent jobs visible.
mod local;
mod plan;
mod report;
mod stage;
#[cfg(test)]
mod tests;

use anyhow::{Context, Result, ensure};
use clap::Subcommand;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::fs;
use std::path::{Path, PathBuf};

const CONFIG: &str = "https://raw.githubusercontent.com/OpenModelica/OpenModelicaLibraryTesting/master/configs/conf.json";
const INDEX: &str = "https://libraries.openmodelica.org/index/v1/index.json";
const REPORTS: &str = "https://libraries.openmodelica.org/branches/master";

#[derive(Debug, clap::Args, Clone, PartialEq, Eq, Default)]
pub(super) struct Options {
    /// Isolated package manager root for a focused library comparison
    #[arg(long, requires_all = ["sim_targets_file", "results_dir"],
        conflicts_with_all = ["shard", "merge_shards", "refresh_parity", "no_omc_reference", "quality_baseline",
           "include_modelica_test", "include_library", "require_selected_targets_success", "sim_match",
           "sim_limit", "sim_set", "sim_set_limit", "target_scope", "promoted_asset", "rerun_timeouts_alone",
           "flush_subnormals_timing_only"])]
    pub(super) library_root: Option<PathBuf>,
    /// Same package revisions with OpenModelica's native ModelicaServices
    #[arg(long, requires = "library_root")]
    pub(super) omc_library_root: Option<PathBuf>,
}

impl Options {
    pub(super) fn apply(&self, config: &mut serde_json::Map<String, serde_json::Value>) {
        if let Some(dir) = &self.library_root {
            config.insert(
                "library_root".into(),
                dir.to_string_lossy().into_owned().into(),
            );
            config.insert("all_omc_targets".into(), true.into());
        }
        if let Some(dir) = &self.omc_library_root {
            config.insert(
                "omc_library_root".into(),
                dir.to_string_lossy().into_owned().into(),
            );
        }
    }

    pub(super) fn resolve(&mut self, root: &Path) -> Result<()> {
        for dir in [&mut self.library_root, &mut self.omc_library_root]
            .into_iter()
            .flatten()
        {
            *dir = root.join(&*dir).canonicalize()?;
        }
        Ok(())
    }
}

#[derive(Debug, clap::Args, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct Selection {
    /// OpenModelica report ID
    #[arg(long, default_value = "Buildings_latest")]
    only: String,
    /// Reproduce one reported model and keep its working files
    #[arg(long)]
    model: Option<String>,
}

#[derive(Debug, Subcommand, Clone, PartialEq, Eq)]
pub(crate) enum Survey {
    /// Run the complete comparison locally and write a browsable report
    Run(local::Run),
    /// Freeze the OMC report rosters, package index and GitHub job matrix
    Plan {
        #[arg(long)]
        out: PathBuf,
        #[command(flatten)]
        selection: Selection,
    },
    /// Install the exact tested package in an isolated directory
    Stage {
        #[arg(long)]
        plan: PathBuf,
        #[arg(long)]
        task: usize,
        #[arg(long)]
        out: PathBuf,
    },
    /// Join the shard artifacts to the planned models and render the public report
    Report {
        #[arg(long)]
        plan: PathBuf,
        #[arg(long)]
        artifacts: PathBuf,
        #[arg(long)]
        out: PathBuf,
        #[arg(long)]
        commit: String,
        #[arg(long)]
        run: u64,
    },
}

#[derive(Debug, Deserialize, Serialize)]
struct Plan {
    config_sha256: String,
    index_sha256: String,
    focused: bool,
    libraries: Vec<Library>,
    tasks: Vec<Task>,
}

#[derive(Debug, Deserialize, Serialize)]
struct Library {
    id: String,
    package: String,
    extras: Vec<(String, String)>,
    roster: Option<Roster>,
    error: Option<String>,
}

#[derive(Debug, Deserialize, Serialize)]
struct Upstream {
    version: String,
    total: usize,
    compiled: usize,
    simulated: usize,
    verified: usize,
    excluded: std::collections::BTreeMap<String, String>,
}

#[derive(Debug, Deserialize, Serialize)]
struct Roster {
    upstream: Upstream,
    tested: String,
    digest: String,
    version: String,
    sha: String,
    models: Vec<String>,
    nonstandard: std::collections::BTreeSet<String>,
}

#[derive(Debug, Deserialize, Serialize)]
struct Task {
    library: usize,
    start: usize,
    end: usize,
}

impl Library {
    fn url(&self) -> String {
        format!("{REPORTS}/{0}/{0}.html", self.id)
    }
}

fn identifier(name: &str) -> bool {
    !name.contains('.') && model_token(name)
}

/// Validate the unquoted ASCII names accepted by the OMC survey. The
/// complete token stays opaque when passed to the compiler and OMC.
fn model_token(name: &str) -> bool {
    let mut initial = true;
    for byte in name.bytes() {
        match byte {
            b'a'..=b'z' | b'A'..=b'Z' | b'_' => initial = false,
            b'0'..=b'9' if !initial => {}
            b'.' if !initial => initial = true,
            _ => return false,
        }
    }
    !initial
}

fn version_token(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= 128
        && value
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"._+-".contains(&c))
}

fn revision(sha: &str) -> bool {
    sha.len() == 40 && sha.bytes().all(|c| c.is_ascii_hexdigit())
}

fn digest(bytes: &[u8]) -> String {
    format!("{:x}", Sha256::digest(bytes))
}

fn write(path: &Path, value: &impl Serialize) -> Result<()> {
    fs::write(path, serde_json::to_vec(value)?).with_context(|| format!("write {}", path.display()))
}

fn read(path: &Path) -> Result<Vec<u8>> {
    fs::read(path).with_context(|| format!("read {}", path.display()))
}

fn load(dir: &Path) -> Result<Plan> {
    let plan: Plan = serde_json::from_slice(&read(&dir.join("plan.json"))?)?;
    ensure!(
        plan.index_sha256 == digest(&read(&dir.join("index.json"))?),
        "package index changed"
    );
    ensure!(
        plan.config_sha256 == digest(&read(&dir.join("conf.json"))?),
        "OMC configuration changed"
    );
    Ok(plan)
}

struct SurveyTools {
    fetch: fn(&str) -> Result<Vec<u8>>,
    omc: PathBuf,
    harness: PathBuf,
}

pub(crate) fn run(root: &Path, command: Survey) -> Result<()> {
    let tools = SurveyTools {
        fetch: crate::http_fetch::download_to_memory,
        omc: "omc".into(),
        harness: std::env::current_exe()?,
    };
    run_with(root, command, &tools)
}

fn run_with(root: &Path, command: Survey, tools: &SurveyTools) -> Result<()> {
    match command {
        Survey::Run(args) => local::run(root, args, tools),
        Survey::Plan { out, selection } => plan::build(&out, &selection, tools),
        Survey::Stage { plan, task, out } => stage::prepare(&plan, task, &out, tools),
        Survey::Report {
            plan,
            artifacts,
            out,
            commit,
            run,
        } => report::render(&load(&plan)?, &artifacts, &out, &commit, run),
    }
}
