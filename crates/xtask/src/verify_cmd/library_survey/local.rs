//! Execute the same planned jobs on a workstation, retaining compact
//! evidence after each job. Resume accepts only verified, matching rows.
use super::*;
use std::process::Command;

#[derive(Debug, clap::Args, Clone, PartialEq, Eq)]
pub(crate) struct Run {
    #[command(flatten)]
    selection: Selection,
    /// Store the frozen plan, per-job evidence and report in this directory
    #[arg(long)]
    out: Option<PathBuf>,
    /// Parallel workers for compilation, simulation and OMC
    #[arg(long, default_value_t=3, value_parser=clap::value_parser!(u16).range(1..))]
    jobs: u16,
    /// Continue an interrupted run against its frozen package index
    #[arg(long)]
    resume: bool,
    /// Directory containing the four prebuilt harness binaries
    #[arg(long)]
    prebuilt_dir: Option<PathBuf>,
}

const EVIDENCE: &[&str] = &[
    "msl_results.json",
    "omc_simulation_reference.json",
    "sim_trace_comparison.json",
    "msl_band_table.json",
];

fn head(root: &Path) -> Result<String> {
    let rev = xtask::git_at(root).args(["rev-parse", "HEAD"]).output()?;
    let sha = String::from_utf8(rev.stdout)?.trim().to_owned();
    ensure!(
        rev.status.success() && revision(&sha),
        "unable to resolve the checkout revision"
    );
    Ok(sha)
}

fn directory(root: &Path, args: &Run, commit: &str, tools: &SurveyTools) -> Result<PathBuf> {
    let sel = &args.selection;
    let name = &sel.only;
    ensure!(
        version_token(name) && !name.starts_with('.'),
        "invalid report selection"
    );
    let default = root.join("target/library-survey").join(name);
    let default = if let Some(m) = &sel.model {
        ensure!(m.split('.').all(identifier), "invalid model");
        default.join("reproduce").join(&digest(m.as_bytes())[..16])
    } else {
        default
    };
    let chosen = args.out.as_ref().map_or(default, |dir| root.join(dir));
    fs::create_dir_all(&chosen)?;
    let out = chosen.canonicalize()?;
    let identity = serde_json::json!({"selection":sel,"commit":commit});
    let file = out.join("run.json");
    if args.resume {
        ensure!(
            serde_json::from_slice::<serde_json::Value>(&read(&file)?)? == identity,
            "the checkout or library selection changed, use a separate --out"
        );
    } else {
        ensure!(
            fs::read_dir(&out)?.next().is_none(),
            "{} already contains a run, use --resume or a new --out",
            out.display()
        );
        write(&file, &identity)?;
    }
    let plan = out.join("plan");
    if !plan.join("plan.json").is_file() {
        plan::build(&plan, sel, tools)?;
    }
    fs::create_dir_all(out.join("artifacts"))?;
    Ok(out)
}

fn command(
    args: &Run,
    source: &Path,
    targets: &Path,
    results: &Path,
    tools: &SurveyTools,
) -> Command {
    let omc = source.join("home/.openmodelica/libraries");
    let mut cmd = Command::new(&tools.harness);
    cmd.env("OPENMODELICALIBRARY", &omc)
        .args(["verify", "msl-parity", "--library-root"])
        .arg(source.join("rumoca"))
        .arg("--omc-library-root")
        .arg(&omc)
        .arg("--sim-targets-file")
        .arg(targets)
        .arg("--results-dir")
        .arg(results)
        .args([
            "--no-remote-quality-baseline",
            "--allow-unmeasured-parity",
            "--budget-profile",
            "ci",
        ])
        .arg("--stage-parallelism")
        .arg(args.jobs.to_string())
        .arg("--sim-parallelism")
        .arg(args.jobs.to_string())
        .arg("--sim-worker-memory-mb")
        .arg("2048")
        .arg("--sim-total-memory-mb")
        .arg((usize::from(args.jobs) * 2048).to_string());
    if let Some(dir) = &args.prebuilt_dir {
        for (flag, name) in [
            ("--prebuilt-test-binary", "msl_tests"),
            ("--prebuilt-model-worker", "rumoca-worker"),
            ("--prebuilt-sim-worker", "rumoca-sim-worker"),
        ] {
            cmd.arg(flag)
                .arg(dir.join(format!("{name}{}", std::env::consts::EXE_SUFFIX)));
        }
    }
    cmd
}

fn execute(
    args: &Run,
    work: &Path,
    id: usize,
    targets: &[String],
    dir: &Path,
    tools: &SurveyTools,
) -> Result<()> {
    let source = work.join("packages");
    let mut inputs: stage::Inputs = serde_json::from_slice(&read(&source.join("inputs.json"))?)?;
    inputs.task = id;
    let temp = tempfile::Builder::new().prefix("job-").tempdir_in(work)?;
    let list = temp.path().join("targets.json");
    write(&list, &targets)?;
    let results = temp.path().join("results");
    let mut cmd = command(args, &source, &list, &results, tools);
    let log = fs::File::create(
        work.parent()
            .context("survey directory")?
            .join(format!("task-{id}.log")),
    )?;
    let outcome = cmd.stdout(log.try_clone()?).stderr(log).status()?;
    if args.selection.model.is_some() {
        println!("Kept model work in {}", temp.keep().display());
    }
    ensure!(outcome.success(), "harness failed, see task-{id}.log");
    fs::create_dir_all(dir)?;
    for file in EVIDENCE {
        if results.join(file).is_file() {
            fs::copy(results.join(file), dir.join(file))?;
        }
    }
    write(&dir.join("inputs.json"), &inputs)
}

struct Session<'a> {
    args: &'a Run,
    tools: &'a SurveyTools,
    out: &'a Path,
    plan: &'a Plan,
    commit: &'a str,
}

impl Session<'_> {
    fn library(&self, lib_id: usize) -> Result<()> {
        let lib = &self.plan.libraries[lib_id];
        let Some(roster) = &lib.roster else {
            return Ok(());
        };
        let work = tempfile::Builder::new()
            .prefix("library-")
            .tempdir_in(self.out)?;
        let source = work.path().join("packages");
        for (id, task) in self
            .plan
            .tasks
            .iter()
            .enumerate()
            .filter(|(_, t)| t.library == lib_id)
        {
            let dir = self
                .out
                .join("artifacts")
                .join(format!("library-results-{id}"));
            println!(
                "{} models {}–{} of {} (task {id})",
                lib.id,
                task.start + 1,
                task.end,
                roster.models.len()
            );
            if report::checked(self.plan, id, &dir, self.commit).is_ok() {
                println!("Reusing verified results");
                continue;
            }
            if !source.exists() {
                stage::prepare(&self.out.join("plan"), id, &source, self.tools)?;
            }
            if dir.exists() {
                let old = tempfile::tempdir_in(self.out)?;
                fs::rename(&dir, old.path().join("incomplete"))?;
                println!("Moved incomplete evidence to {}", old.keep().display());
            }
            let models = &roster.models[task.start..task.end];
            let result = execute(self.args, work.path(), id, models, &dir, self.tools)
                .and_then(|()| report::checked(self.plan, id, &dir, self.commit));
            if let Err(err) = result {
                eprintln!("Task {id} failed. {err:#}");
            }
            if self.args.selection.model.is_some() {
                println!("Source files and traces in {}", work.keep().display());
                return Ok(());
            }
            // Publish progress even if a later task is interrupted.
            let _ = self.render();
        }
        Ok(())
    }

    fn render(&self) -> Result<()> {
        report::render(
            self.plan,
            &self.out.join("artifacts"),
            &self.out.join("report"),
            self.commit,
            0,
        )
    }
}

pub(super) fn run(root: &Path, args: Run, tools: &SurveyTools) -> Result<()> {
    let commit = head(root)?;
    let out = directory(root, &args, &commit, tools)?;
    let plan = load(&out.join("plan"))?;
    let session = Session {
        args: &args,
        tools,
        out: &out,
        plan: &plan,
        commit: &commit,
    };
    println!("Library survey output in {}", out.display());
    for (id, lib) in plan.libraries.iter().enumerate() {
        if let Err(err) = session.library(id) {
            eprintln!("{} failed. {err:#}", lib.id);
        }
    }
    let result = session.render();
    println!(
        "Library report in {}",
        out.join("report/index.html").display()
    );
    result
}
