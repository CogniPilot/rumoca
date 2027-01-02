//! Public Markdown and machine-readable results. Only verified measurements
//! enter a count. Always write the report before signaling a partial run.
mod data;

use super::*;
use std::fmt::Write as _;

use data::Results;

const REPO: &str = "https://github.com/CogniPilot/rumoca";

fn safe(value: &str) -> String {
    value
        .chars()
        .take(200)
        .map(|c| {
            if c.is_ascii_alphanumeric() || " ._+-/:".contains(c) {
                c
            } else {
                ' '
            }
        })
        .collect()
}

fn row(library: &Library, results: &Results) -> String {
    let t = &results.totals;
    let count = library
        .roster
        .as_ref()
        .map(|r| r.models.len().to_string())
        .unwrap_or_else(|| "?".into());
    let high = if t.compared == 0 {
        "unmeasured".into()
    } else {
        t.high.to_string()
    };
    let flag = if results.problems.is_empty() {
        ""
    } else {
        " ⚠"
    };
    format!(
        "| [{}](libraries/{}.md){} | {}/{} | {} | {} | {} | {} | {} | {} | {} | {} | {} | {} | {} |",
        library.id,
        library.id,
        flag,
        t.received,
        count,
        t.compiled,
        t.balanced,
        t.rumoca_completed,
        t.omc_completed,
        t.compared,
        high,
        t.near,
        t.deviation,
        t.fallback,
        t.skipped,
        t.missing_trace
    )
}

fn write_blockers(page: &mut String, roster: &Roster, results: &Results) -> Result<()> {
    let mut groups = std::collections::BTreeMap::new();
    for m in &results.models {
        if roster.upstream.excluded.contains_key(&m.name) || m.band == "high" {
            continue;
        }
        let stage = if m.phase != "Success" {
            &m.phase
        } else if m.rumoca != "sim_ok" {
            &m.rumoca
        } else if m.omc != "success" {
            &m.omc
        } else {
            &m.band
        };
        let entry = groups.entry((stage, &m.reason)).or_insert((0, &m.name));
        entry.0 += 1;
    }
    if groups.is_empty() {
        return Ok(());
    }
    let mut groups = groups.into_iter().collect::<Vec<_>>();
    groups.sort_by_key(|(_, (count, _))| std::cmp::Reverse(*count));
    page.push_str("## Most common blockers on models simulated upstream\n\n| Stage or outcome | Reason | Models | First example |\n|---|---|---:|---|\n");
    for ((stage, reason), (count, name)) in groups.iter().take(15) {
        writeln!(
            page,
            "| {} | {} | {count} | `{name}` |",
            safe(stage),
            safe(reason)
        )?;
    }
    page.push('\n');
    Ok(())
}

fn details(lib: &Library, results: &Results, origin: &str) -> Result<String> {
    let mut page = format!(
        "# {}\n\n[All libraries](../README.md) · [OMC target list]({})\n\n{origin}\n\n",
        lib.id,
        lib.url()
    );
    if let Some(r) = &lib.roster {
        writeln!(
            page,
            "Version **{}** at `{}`. OMC started its upstream run on {}.\n",
            safe(&r.version),
            safe(&r.sha),
            safe(&r.tested)
        )?;
        let u = &r.upstream;
        writeln!(
            page,
            "OpenModelica {} reported {} models, {} compiled, {} simulated, and {} verified against its stored references.\n",
            safe(&u.version),
            u.total,
            u.compiled,
            u.simulated,
            u.verified
        )?;
        writeln!(page, "{}\n", results.cohort.summary())?;
        page.push_str("Every upstream simulation counts toward the trace target, including missing jobs and local failures. Strict-high uses fresh OMC traces.\n\n");
        write_blockers(&mut page, r, results)?;
        writeln!(
            page,
            "To inspect one failure, replace `MODEL` with the full name from the table.\n\n```sh\ncargo xtask verify library-survey run --only {} --model MODEL\n```\n",
            lib.id
        )?;
    }
    for issue in &results.problems {
        writeln!(page, "- {}", safe(issue))?;
    }
    let t = &results.totals;
    writeln!(
        page,
        "\n{} results. Of {} trace candidates, {} were compared, {} skipped and {} missing traces.\n",
        t.received, t.candidates, t.compared, t.skipped, t.missing_trace
    )?;
    if t.compared == 0 {
        writeln!(page, "**Parity unmeasured.**\n")?;
    }
    if !results.omc_versions.is_empty() {
        let versions = results
            .omc_versions
            .iter()
            .map(|v| safe(v))
            .collect::<Vec<_>>()
            .join(", ");
        writeln!(
            page,
            "The reference compiler was OpenModelica {versions}.\n"
        )?;
        writeln!(page, "<details><summary>Installed packages</summary>\n")?;
        for (name, pkg) in &results.packages {
            writeln!(
                page,
                "- {} {} at `{}`",
                safe(name),
                safe(&pkg.version),
                safe(&pkg.sha)
            )?;
        }
        writeln!(page, "\n</details>\n")?;
    }
    if let Some(r) = &lib.roster
        && !r.nonstandard.is_empty()
    {
        writeln!(
            page,
            "† marks upstream examples requiring nonstandard behavior. OMC flagged {} in this configuration.\n",
            r.nonstandard.len()
        )?;
    }
    write_models(&mut page, lib, results)?;
    Ok(page)
}

fn write_models(page: &mut String, lib: &Library, results: &Results) -> Result<()> {
    page.push_str("The last numeric column gives the largest bounded normalized L1 error across compared channels.\n\n");
    page.push_str("| Model | Upstream | Compile | Balanced | Rumoca | Local OMC | Trace band | Channels | Max L1 | Reason |\n|---|---|---|---|---|---|---|---:|---:|---|\n");
    for m in &results.models {
        let mark = if lib
            .roster
            .as_ref()
            .is_some_and(|r| r.nonstandard.contains(&m.name))
        {
            " †"
        } else {
            ""
        };
        let balanced = match m.balanced {
            Some(true) => "yes",
            Some(false) => "no",
            None => "—",
        };
        let channels = m
            .compared_variables
            .map_or_else(|| "—".to_owned(), |v| v.to_string());
        let error = m
            .max_channel_bounded_normalized_l1
            .map_or_else(|| "—".to_owned(), |v| format!("{v:.3e}"));
        writeln!(
            page,
            "| `{}`{} | {} | {} | {} | {} | {} | {} | {} | {} | {} |",
            m.name,
            mark,
            match lib
                .roster
                .as_ref()
                .and_then(|r| r.upstream.excluded.get(&m.name))
                .map(String::as_str)
            {
                Some("compilation") => "compile failed",
                Some(_) => "simulation failed",
                None => "simulated",
            },
            safe(&m.phase),
            balanced,
            safe(&m.rumoca),
            safe(&m.omc),
            safe(&m.band),
            channels,
            error,
            safe(&m.reason)
        )?;
    }
    Ok(())
}

fn intro(origin: &str, plan: &Plan) -> String {
    let requested: usize = plan
        .libraries
        .iter()
        .filter_map(|lib| lib.roster.as_ref())
        .map(|r| r.models.len())
        .sum();
    format!(
        "# Rumoca library survey\n\n{origin}\n\n[OpenModelica suite]({CONFIG}) · [Results and source revisions](results.json)\n\n\
    Configurations requested **{}** · Models in available rosters **{requested}**. Each library links to its model results. ⚠ marks missing evidence.\n\n\
    **High** counts strict-high trace comparisons. The Rumoca and OMC columns count completed simulations independently. \
    Skipped and missing traces use the comparator's counts. A failed build can prevent comparison before either count applies.\n\n\
    | Library | Results / planned | Compiled | Balanced | Rumoca | OMC | Compared | High | Near | Deviation | Fallback | Skipped | Missing |\n\
    |---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|\n",
        plan.libraries.len()
    )
}

pub(super) fn checked(plan: &Plan, id: usize, dir: &Path, commit: &str) -> Result<()> {
    let shard = data::shard(plan, id, dir, commit)?;
    println!(
        "{} model results, {} compared",
        shard.models.len(),
        shard.models.iter().filter(|m| m.band != "absent").count()
    );
    Ok(())
}

fn collect(plan: &Plan, artifacts: &Path, commit: &str, lib_id: usize) -> Results {
    let lib = &plan.libraries[lib_id];
    let mut results = Results::default();
    if let Some(reason) = &lib.error {
        results.problems.push(reason.clone());
    }
    for (index, task) in plan
        .tasks
        .iter()
        .enumerate()
        .filter(|(_, t)| t.library == lib_id)
    {
        let dir = artifacts.join(format!("library-results-{index}"));
        let checked =
            data::shard(plan, index, &dir, commit).and_then(|shard| results.record(shard));
        if let Err(error) = checked {
            results.problems.push(format!(
                "Missing models {} through {}. Task {index} failed validation. {}",
                task.start + 1,
                task.end,
                error
                    .to_string()
                    .replace(&dir.to_string_lossy().to_string(), "artifact")
            ));
            if let Some(r) = &lib.roster {
                results.unavailable(&r.models[task.start..task.end]);
            }
        }
    }
    if let Some(roster) = &lib.roster {
        results.models.sort_by(|a, b| a.name.cmp(&b.name));
        results.cohort = data::Cohort::measure(roster, &results.models);
    }
    results
}

/// Keep a downloaded report usable from a file URL. The Pages copy uses
/// the same viewer with its empty snapshot and retrieves the nightly JSON.
fn write_dashboard(out: &Path) -> Result<()> {
    let root = crate::repo_root();
    let assets = root.join("packages/library-report");
    for file in ["report.js", "report.css"] {
        fs::copy(assets.join(file), out.join(file))?;
    }
    fs::copy(root.join("assets/brand/rumoca.svg"), out.join("rumoca.svg"))?;
    let template = fs::read_to_string(assets.join("index.html"))
        .context("read packages/library-report/index.html")?;
    let slot = r#"id="snapshot">null</script>"#;
    ensure!(template.contains(slot), "missing dashboard snapshot slot");
    let json = fs::read_to_string(out.join("results.json"))?.replace('<', r"\u003c");
    let html = template.replacen(slot, &format!(r#"id="snapshot">{json}</script>"#), 1);
    fs::write(out.join("index.html"), html)?;
    Ok(())
}

pub(super) fn render(
    plan: &Plan,
    artifacts: &Path,
    out: &Path,
    commit: &str,
    run: u64,
) -> Result<()> {
    ensure!(revision(commit), "invalid run identity");
    let pages = out.join("libraries");
    fs::create_dir_all(&pages)?;
    let run_link = if run == 0 {
        "Local run".into()
    } else {
        format!("[GitHub Actions run {run}]({REPO}/actions/runs/{run})")
    };
    let origin = format!("{run_link} · [`{commit}`]({REPO}/commit/{commit})");
    let mut page = intro(&origin, plan);
    let mut records = Vec::new();
    let mut missing = 0;
    let mut compared = 0;
    let mut skipped = 0;
    let mut missing_trace = 0;
    let mut high = 0;
    let mut received = 0;
    let mut summaries = String::new();
    for (lib_id, lib) in plan.libraries.iter().enumerate() {
        ensure!(version_token(&lib.id), "invalid report ID");
        let results = collect(plan, artifacts, commit, lib_id);
        missing += results.problems.len();
        compared += results.totals.compared;
        skipped += results.totals.skipped;
        missing_trace += results.totals.missing_trace;
        high += results.totals.high;
        received += results.totals.received;
        if lib.roster.is_some() {
            writeln!(summaries, "\n**{}** {}\n", lib.id, results.cohort.summary())?;
        }
        writeln!(page, "{}", row(lib, &results))?;
        fs::write(
            pages.join(format!("{}.md", lib.id)),
            details(lib, &results, &origin)?,
        )?;
        records.push(serde_json::json!({"library":lib, "results":results}));
    }
    let totals = if compared == 0 {
        format!(
            "**Parity unmeasured.** {received} results. {skipped} skipped and {missing_trace} missing traces."
        )
    } else {
        format!(
            "**{high} strict-high out of {compared} comparisons** across {received} reported model runs. The comparator skipped {skipped} and flagged {missing_trace} missing traces."
        )
    };
    let flag = if missing > 0 {
        "**Incomplete survey.** "
    } else {
        ""
    };
    page = page.replacen(
        &origin,
        &format!("{origin}\n\n{flag}{summaries}\nAcross the full roster, {totals}"),
        1,
    );
    write(
        &out.join("results.json"),
        &serde_json::json!({
            "schema":1,"generated_at":std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH)?.as_secs(),
            "commit":commit,"run":run,"config_sha256":plan.config_sha256,"index_sha256":plan.index_sha256,
            "focused":plan.focused,"problems":missing,"libraries":records
        }),
    )?;
    fs::write(out.join("README.md"), page)?;
    write_dashboard(out)?;
    ensure!(
        missing == 0,
        "incomplete survey: {missing} problems, see the library report"
    );
    ensure!(compared > 0, "parity unmeasured across the entire survey");
    Ok(())
}
