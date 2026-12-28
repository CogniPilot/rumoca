// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the two timed arms and the independent, full-clip policy scores.

use super::{SCHEDULE, check_submissions, measured_rate};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context, Result, ensure};
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, path::Path};
use zip::ZipArchive;

struct ResultRow {
    count: u32,
    seconds: f64,
    rate: f64,
    score: f64,
    completed: usize,
    protocol: Value,
    clips: Value,
    learner: Value,
}

// ZIP timestamps and run metadata can change without changing any weights.
fn initial_actor(dir: &Path) -> Result<BTreeMap<String, Vec<u8>>> {
    let mut actor = ZipArchive::new(fs::File::open(dir.join("ckpt/actor_000000.npz"))?)?;
    let mut weights = BTreeMap::new();
    for index in 0..actor.len() {
        let mut file = actor.by_index(index)?;
        if file.name().starts_with("actor/") {
            let mut digest = Sha256::new();
            std::io::copy(&mut file, &mut digest)?;
            let previous = weights.insert(file.name().to_string(), digest.finalize().to_vec());
            ensure!(previous.is_none(), "duplicate actor parameter");
        }
    }
    ensure!(!weights.is_empty(), "empty actor");
    Ok(weights)
}

fn read(dir: &Path, file: &str) -> Result<Value> {
    Ok(serde_json::from_slice(&fs::read(dir.join(file))?)?)
}

fn check_clips(eval: &Value, result: &Value, hashes: &Value) -> Result<usize> {
    let clips = eval["clips"].as_array().context("missing clip order")?;
    let scores = result["per_clip"]
        .as_array()
        .context("missing clip results")?;
    let data = hashes.as_object().context("missing clip hashes")?;
    let mut seen = std::collections::BTreeSet::new();
    let mut total = 0.0;
    ensure!(
        clips.len() == 40 && scores.len() == 40 && data.len() == 40,
        "expected 40 LAFAN1 clips"
    );
    for (clip, score) in clips.iter().zip(scores) {
        let name = clip.as_str().context("expected a clip name")?;
        total += score["return"].as_f64().context("expected a clip return")?;
        ensure!(
            data.contains_key(name)
                && seen.insert(name)
                && score["clip"] == *clip
                && score["return"].is_number()
                && score.get("fall_s").is_some(),
            "missing or repeated clip {name}"
        );
    }
    // NablaPO rounds per-clip returns to four decimal places in its export.
    let reported = result["full_norm_return"]
        .as_f64()
        .context("missing return")?;
    ensure!(
        (reported - total / clips.len() as f64).abs() <= 0.0000501,
        "mean full-clip return disagrees with per-clip scores"
    );
    let failures = scores.iter().filter(|s| !s["fall_s"].is_null()).count();
    ensure!(
        result["failed_clips"] == failures,
        "inconsistent fall count"
    );
    Ok(clips.len() - failures)
}

fn arm(dir: &Path, worlds: u32, interval: bool) -> Result<ResultRow> {
    let count = fs::read_to_string(dir.join("DONE"))?
        .trim()
        .parse::<u32>()?;
    ensure!(
        (3..=SCHEDULE).contains(&count) && !dir.join("DIVERGED").exists(),
        "incomplete run"
    );
    let log = fs::read_to_string(dir.join("log.jsonl"))?;
    let rate = measured_rate(&log, worlds, count, interval)?;
    let meta = read(dir, "run.jsonl")?;
    let physics = &meta["task"]["physics"];
    if interval {
        let calls = fs::read_to_string(dir.join("rumoca-submissions.tsv"))?;
        let (cubin, adapter) = check_submissions(&calls, worlds, count)?;
        ensure!(
            physics["engine"] == "rumoca"
                && physics["cubin"] == cubin
                && physics["adapter"] == adapter,
            "inconsistent Rumoca engine record"
        );
    } else {
        ensure!(
            physics["engine"] == "g1" && physics["version"].is_string(),
            "expected NablaEngine G1"
        );
    }
    let budget = 3600.
        * meta["budget"]["hours"]
            .as_f64()
            .context("missing time budget")?;
    let mut lines = log.lines().rev();
    let seconds = |text: &str| -> Result<f64> {
        serde_json::from_str::<Value>(text)?["wall_s"]
            .as_f64()
            .context("missing wall time")
    };
    let wall = seconds(lines.next().context("no updates")?)?;
    let prior = seconds(lines.next().context("no prior update")?)?;
    ensure!(
        budget > prior && (wall >= budget || count == SCHEDULE),
        "run did not end at the requested budget"
    );
    let eval = read(dir, "eval_lafan1_nominal_origin.json")?;
    let result = &eval["results"][count.to_string()];
    let p = &result["provenance"];
    let actor = dir.join(format!("ckpt/actor_{count:06}.npz"));
    ensure!(
        result["update"] == count
            && result["actor"] == "ema"
            && p["checkpoint_sha256"] == hash(&actor)?
            && p["config_sha256"] == hash(&dir.join("config.resolved.toml"))?
            && p["simulator"] == "warp"
            && p["protocol"] == "lafan1_nominal_origin"
            && p["protocol_sha256"].is_string()
            && p["protocol_sha256"] == eval["protocol"]["sha256"]
            && p["gpu"] == meta["gpu"]
            && p["nablapo"].is_string(),
        "stale or incompatible evaluation"
    );
    Ok(ResultRow {
        count,
        seconds: wall,
        rate,
        completed: check_clips(&eval, result, &meta["task"]["data_sha256"])?,
        score: result["full_norm_return"]
            .as_f64()
            .context("missing full-clip return")?,
        learner: p["nablapo"].clone(),
        protocol: eval["protocol"].clone(),
        clips: eval["clips"].clone(),
    })
}

pub(crate) fn compare(candidate: &Path, reference: &Path) -> Result<()> {
    let cfg = fs::read_to_string(candidate.join("config.resolved.toml"))?;
    ensure!(
        cfg == fs::read_to_string(reference.join("config.resolved.toml"))?,
        "resolved training configurations differ"
    );
    let table: toml::Table = toml::from_str(&cfg)?;
    let worlds = u32::try_from(
        table
            .get("learner")
            .and_then(|t| t.get("num_envs"))
            .and_then(toml::Value::as_integer)
            .context("missing batch")?,
    )?;
    let mut info = read(candidate, "run.jsonl")?;
    let mut other = read(reference, "run.jsonl")?;
    for run in [&mut info, &mut other] {
        ensure!(
            run["gpu"].is_string()
                && run["resume"].is_null()
                && run["task"]["frames"] == 441120
                && run["budget"]["updates"] == SCHEDULE,
            "wrong tracking run"
        );
        run["start"] = Value::Null;
        run["task"]["physics"] = Value::Null;
    }
    ensure!(
        info == other && initial_actor(candidate)? == initial_actor(reference)?,
        "different corpus, device, budget or initial actor"
    );
    let r = arm(candidate, worlds, true)?;
    let n = arm(reference, worlds, false)?;
    ensure!(
        r.clips == n.clips && r.protocol == n.protocol && r.learner == n.learner,
        "incompatible scores"
    );
    println!(
        "G1 LAFAN1, {worlds} worlds, {}. Two warmups excluded from rates.",
        info["gpu"]
    );
    for (name, a) in [("NablaEngine", &n), ("Rumoca", &r)] {
        println!(
            "{name}: {} updates in {:.3} s, {:.1} steps/s, {:.6} return, {}/40 completed",
            a.count, a.seconds, a.rate, a.score, a.completed
        );
    }
    println!(
        "Rumoca / NablaEngine throughput {:.4}x, return difference {:+.6}",
        r.rate / n.rate,
        r.score - n.score
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{Value, check_clips, check_submissions};
    use serde_json::json;

    #[test]
    fn requires_complete_pullbacks_even_when_an_extra_forward_sweep_ran() {
        let valid = "header\n2048\t20014\t19264\tsolver\tadapter\n";
        assert_eq!(
            check_submissions(valid, 2048, 301).ok(),
            Some(("solver", "adapter"))
        );
        for invalid in [
            valid.replace("2048", "512"),
            valid.replace("19264", "19263"),
            valid.replace("20014", "10014"),
            valid.repeat(2),
        ] {
            assert!(check_submissions(&invalid, 2048, 301).is_err());
        }
    }

    #[test]
    fn full_clip_mean_counts_falls_and_rejects_substitution() {
        let mut hashes = json!({});
        let mut rows = vec![];
        let mut clips = vec![];
        for i in 0..40 {
            let name = format!("motion-{i}");
            hashes[&name] = json!("data");
            rows.push(json!({"clip":name, "return":0.5, "fall_s": Value::Null}));
            clips.push(name);
        }
        rows[3]["fall_s"] = json!(3.0);
        let eval = json!({"clips": clips});
        let mut result = json!({"per_clip":rows, "full_norm_return":0.50004, "failed_clips":1});
        assert_eq!(check_clips(&eval, &result, &hashes).ok(), Some(39));
        result["failed_clips"] = json!(0);
        assert!(check_clips(&eval, &result, &hashes).is_err());
        result["failed_clips"] = json!(1);
        result["full_norm_return"] = json!(0.5001);
        assert!(check_clips(&eval, &result, &hashes).is_err());
        result["full_norm_return"] = json!(0.5);
        result["per_clip"][39]["clip"] = json!("motion-0");
        assert!(check_clips(&eval, &result, &hashes).is_err());
    }
}
