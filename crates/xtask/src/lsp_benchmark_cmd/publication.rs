//! Each attempt owns its evidence. A single atomic replacement publishes the
//! last successful report and the relative directory of its immutable files.

use std::io::Write;

use super::*;

const REPORT: &str = "lsp-msl-completion-report.json";
const ATTEMPT: &str = "attempt.json";

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Record<'a> {
    run_directory: &'a Path,
    #[serde(flatten)]
    outcome: Outcome<'a>,
}

#[derive(Serialize)]
#[serde(tag = "status", rename_all = "camelCase")]
enum Outcome<'a> {
    Incomplete,
    Failed {
        error: String,
    },
    Complete {
        #[serde(flatten)]
        report: &'a LspMslCompletionBenchmarkReport,
    },
    BudgetMiss {
        #[serde(flatten)]
        report: &'a LspMslCompletionBenchmarkReport,
    },
}

pub(super) fn run(
    root: &Path,
    collect: impl FnOnce(&Path) -> Result<LspMslCompletionBenchmarkReport>,
) -> Result<()> {
    let store = root.join("target/lsp-msl-benchmark");
    fs::create_dir_all(&store)?;
    let dir = tempfile::Builder::new()
        .prefix("run-")
        .tempdir_in(&store)?
        .keep();
    let name = Path::new(dir.file_name().context("missing run directory name")?);
    let attempt = dir.join(ATTEMPT);

    // A killed process cannot run a destructor. Mark the attempt incomplete
    // before any child can write, and never infer completion from file presence.
    replace(&attempt, &encode(name, Outcome::Incomplete)?)?;
    replace(
        &store.join("latest-attempt.json"),
        &serde_json::to_vec(&json!({"runDirectory": name}))?,
    )?;
    println!("Timing Dir: {}", display_output_path(root, &dir));
    let result = collect(&dir).and_then(|report| {
        println!("{}", render_lsp_completion_table(&report));
        if report
            .lsp_api_validation
            .warm_latency_snapshot
            .within_budget()
        {
            let success = encode(name, Outcome::Complete { report: &report })?;
            replace(&attempt, &success)?;
            replace(&store.join(REPORT), &success)?;
        } else {
            // Budgets are advisory in this command. Keep the full result, but
            // don't replace the last successful run with an over-budget one.
            replace(
                &attempt,
                &encode(name, Outcome::BudgetMiss { report: &report })?,
            )?;
            eprintln!("Latency budget missed. Last successful report unchanged.");
        }
        println!("Report JSON: {}", display_output_path(root, &attempt));
        Ok(())
    });
    if let Err(error) = result {
        let failure = encode(
            name,
            Outcome::Failed {
                error: format!("{error:#}"),
            },
        )?;
        replace(&attempt, &failure)
            .with_context(|| format!("could not record benchmark failure: {error:#}"))?;
        return Err(error);
    }
    Ok(())
}

pub(super) fn record_budget_miss(dir: &Path, snapshot: &WarmLatencySnapshot) -> Result<()> {
    replace(
        &dir.join("warm-latency.json"),
        &serde_json::to_vec_pretty(snapshot)?,
    )
}

fn encode(run_directory: &Path, outcome: Outcome<'_>) -> Result<Vec<u8>> {
    Ok(serde_json::to_vec_pretty(&Record {
        run_directory,
        outcome,
    })?)
}

fn replace(path: &Path, bytes: &[u8]) -> Result<()> {
    let mut temp =
        tempfile::NamedTempFile::new_in(path.parent().context("missing report directory")?)?;
    temp.write_all(bytes)?;
    temp.write_all(b"\n")?;
    temp.persist(path)
        .with_context(|| format!("publish {}", path.display()))?;
    Ok(())
}
