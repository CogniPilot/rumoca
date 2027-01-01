//! Use the reported model names, including examples in BaseClasses and
//! Validation. Directory heuristics miss these and include untested classes.

use super::*;
use std::collections::BTreeSet;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Configuration {
    library: String,
    library_version: Option<String>,
    library_version_name_for_tests: Option<String>,
    config_extra_name: Option<String>,
    #[serde(default)]
    extra_libraries: Vec<(String, String)>,
}

impl Configuration {
    fn library(self) -> Result<Library> {
        ensure!(identifier(&self.library), "invalid package identifier");
        let mut id = self.library.clone();
        let suffix = self.library_version_name_for_tests.or(self.library_version);
        for part in [suffix, self.config_extra_name].into_iter().flatten() {
            if part.is_empty() || part == "default" {
                continue;
            }
            ensure!(version_token(&part), "invalid OMC report suffix");
            id.push('_');
            id.push_str(&part);
        }
        Ok(Library {
            id,
            package: self.library,
            extras: self.extra_libraries,
            roster: None,
            error: None,
        })
    }
}

fn between<'a>(html: &'a str, before: &str, after: &str) -> Result<&'a str> {
    html.split_once(before)
        .and_then(|(_, rest)| rest.split_once(after))
        .map(|(s, _)| s.trim())
        .with_context(|| format!("OMC report missing {before}…{after}"))
}

#[derive(Deserialize)]
struct Release {
    version: String,
    sha: String,
}

fn statistics(html: &str, totals: &str) -> Result<Upstream> {
    let numbers = totals
        .split("<td")
        .skip(1)
        .map(|cell| {
            between(cell, ">", "</td>")?
                .parse::<usize>()
                .context("invalid stage count")
        })
        .collect::<Result<Vec<_>>>()?;
    let [total, _, _, _, _, _, compiled, simulated, verified] = numbers.as_slice() else {
        anyhow::bail!("unexpected OMC stage columns");
    };
    ensure!(
        verified <= simulated && simulated <= compiled && compiled <= total,
        "invalid OMC stage totals"
    );
    Ok(Upstream {
        version: between(html, "OpenModelica Version: ", "<")?.to_owned(),
        total: *total,
        compiled: *compiled,
        simulated: *simulated,
        verified: *verified,
        excluded: Default::default(),
    })
}

fn columns(html: &str) -> Result<(usize, usize)> {
    let row = between(html, "<tr><th>Model</th>", "</tr>")?;
    let column = |title: &str| {
        row.split("<th>")
            .position(|s| s.strip_suffix("</th>") == Some(title))
            .with_context(|| format!("missing {title} column in the OMC report"))
    };
    Ok((column("Compile")?, column("Simulate")?))
}

pub(super) fn parse(lib: &Library, bytes: &[u8]) -> Result<Roster> {
    let html = std::str::from_utf8(bytes)?;
    let totals = between(html, "<th>Total</th>", "</table>")?;
    let mut upstream = statistics(html, totals)?;
    let count = upstream.total;
    let columns = columns(html)?;
    let label = between(html, "Tested Library: ", "<pre>")?;
    ensure!(
        label.split_whitespace().next() == Some(&lib.id),
        "wrong OMC report for {}",
        lib.id
    );
    let encoded = between(html, "<pre>", "</pre>")?;
    let metadata: Release = serde_json::from_str(&quick_xml::escape::unescape(encoded)?)?;
    ensure!(
        revision(&metadata.sha) && version_token(&metadata.version),
        "invalid package revision"
    );
    let tested = between(html, "Test started: ", "<")?.to_string();
    let mut models = BTreeSet::new();
    let mut nonstandard = BTreeSet::new();
    for row in html.split("<tr").skip(1) {
        let Some((header, link)) = row.split_once("<a href=\"files/") else {
            continue;
        };
        let name = between(link, ".err\">", "</a>")?;
        let cells = row.split("<td").skip(1).collect::<Vec<_>>();
        let passed = |i: usize| {
            cells
                .get(i)
                .is_some_and(|cell| cell.starts_with(" bgcolor=\"#00FF00\""))
        };
        if !passed(columns.0) {
            upstream
                .excluded
                .insert(name.to_owned(), "compilation".to_string());
        } else if !passed(columns.1) {
            upstream
                .excluded
                .insert(name.to_owned(), "simulation".to_string());
        }
        if header.contains("class=\"invalid\"") {
            nonstandard.insert(name.to_string());
        }
        let mut path = name.split('.');
        ensure!(
            path.next() == Some(&lib.package) && path.all(identifier),
            "unexpected OMC target {name}"
        );
        ensure!(
            models.insert(name.to_owned()),
            "duplicate OMC target {name}"
        );
    }
    ensure!(
        models.len() == count,
        "expected {count} targets, found {}",
        models.len()
    );
    let failed = upstream
        .excluded
        .values()
        .filter(|s| s.as_str() == "compilation")
        .count();
    ensure!(
        upstream.compiled + failed == count
            && upstream.simulated + upstream.excluded.len() == count,
        "OMC per-model compile or simulation results disagree with its totals"
    );
    Ok(Roster {
        upstream,
        tested,
        digest: digest(bytes),
        version: metadata.version,
        sha: metadata.sha,
        models: models.into_iter().collect(),
        nonstandard,
    })
}

pub(super) fn libraries(config: &[u8], only: Option<&str>) -> Result<Vec<Library>> {
    let entries: Vec<Configuration> = serde_json::from_slice(config)?;
    let mut result = Vec::new();
    let mut ids = BTreeSet::new();
    for entry in entries {
        let lib = entry.library()?;
        ensure!(
            ids.insert(lib.id.clone()),
            "duplicate OMC configuration {}",
            lib.id
        );
        if only.is_none_or(|name| name == lib.id) {
            result.push(lib);
        }
    }
    ensure!(!result.is_empty(), "no matching OMC configurations");
    result.sort_by(|a, b| a.id.cmp(&b.id));
    Ok(result)
}

// Adjacent models often share long experiments and large output files.
// Deal the sorted names round-robin, then store each job as a contiguous
// range so resuming always uses the original plan, including older layouts.
pub(super) fn distribute(libraries: &mut [Library]) -> Result<Vec<Task>> {
    let mut tasks = Vec::new();
    for (library, lib) in libraries.iter_mut().enumerate() {
        let Some(roster) = &mut lib.roster else {
            continue;
        };
        let models = &mut roster.models;
        if models.is_empty() {
            continue;
        }
        let count = models.len().div_ceil(180);
        let mut groups = vec![Vec::new(); count];
        for (i, model) in models.drain(..).enumerate() {
            groups[i % count].push(model);
        }
        for group in groups {
            let start = models.len();
            models.extend(group);
            tasks.push(Task {
                library,
                start,
                end: models.len(),
            });
        }
    }
    ensure!(!tasks.is_empty(), "no models in the OMC reports");
    ensure!(
        tasks.len() <= 256,
        "OMC survey exceeds the GitHub matrix limit"
    );
    Ok(tasks)
}

pub(super) fn build(out: &Path, selection: &Selection, tools: &SurveyTools) -> Result<()> {
    fs::create_dir_all(out)?;
    let config = (tools.fetch)(CONFIG)?;
    let index = (tools.fetch)(INDEX)?;
    let mut libraries = libraries(&config, Some(&selection.only))?;
    for lib in &mut libraries {
        match (tools.fetch)(&lib.url()).and_then(|html| parse(lib, &html)) {
            Ok(mut roster) => {
                if let Some(model) = &selection.model {
                    roster.models.retain(|m| m == model);
                    ensure!(
                        roster.models.len() == 1,
                        "{model} is absent from {}",
                        lib.id
                    );
                    roster.nonstandard.retain(|m| m == model);
                }
                println!(
                    "{} {} ({} models)",
                    lib.id,
                    roster.version,
                    roster.models.len()
                );
                lib.roster = Some(roster);
            }
            Err(error) => {
                eprintln!("{} unavailable: {error:#}", lib.id);
                lib.error = Some(format!("{error:#}"));
            }
        }
    }
    let plan = Plan {
        config_sha256: digest(&config),
        index_sha256: digest(&index),
        focused: selection.model.is_some() || selection.only != "Buildings_latest",
        tasks: distribute(&mut libraries)?,
        libraries,
    };
    let matrix=plan.tasks.iter().enumerate().map(|(i,t)| {
        serde_json::json!({"task": i,"name":plan.libraries[t.library].id,"first":t.start+1,"last":t.end})
    }).collect::<Vec<_>>();
    fs::write(out.join("conf.json"), config)?;
    fs::write(out.join("index.json"), index)?;
    write(&out.join("plan.json"), &plan)?;
    write(
        &out.join("matrix.json"),
        &serde_json::json!({"include": matrix}),
    )
}
