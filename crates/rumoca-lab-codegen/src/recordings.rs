//! Compile the Modelica recording script and publish audio to both hosts.
#[cfg(feature = "recordings")]
mod alert;
#[cfg(feature = "recordings")]
mod engine;
#[cfg(feature = "recordings")]
mod pack;
#[cfg(feature = "recordings")]
mod speech;

use crate::{Host, Outputs, flight};
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use serde_json::{Value, json};
use std::fs;

const COMPONENT: &str = "RumPakStd.Entities.F16.PilotDialog";
const ROOT: &str = "modelica/packs/RumPakStd/Entities/F16";
fn names<'a>(table: &'a Value, field: &str) -> Result<Vec<&'a str>> {
    table[field]
        .as_array()
        .with_context(|| format!("Missing {field}"))?
        .iter()
        .map(|name| {
            name.as_str()
                .filter(|s| !s.is_empty())
                .context("Expected a non-empty name")
        })
        .collect()
}

fn script(table: &Value) -> Result<Value> {
    let voices = names(table, "voices")?;
    let mut scripts = vec![json!({}); voices.len()];
    let mut events = Vec::new();
    let mut call = |key: &str, event: String, seat: &str| -> Result<()> {
        let words = names(table, &format!("{key}Call.words"))?;
        let delivery = names(table, &format!("{key}Call.delivery"))?;
        ensure!(
            words.len() == voices.len() && delivery.len() == voices.len(),
            "Incomplete {key} cast"
        );
        ensure!(!events.contains(&event), "Duplicate call {event}");
        for (i, part) in scripts.iter_mut().enumerate() {
            let style = delivery[i];
            let speed = table[style][i]
                .as_f64()
                .filter(|&rate| rate > 0.)
                .with_context(|| format!("Invalid delivery {style} for {event}"))?;
            ensure!(
                words[i].contains("{seat}") != seat.is_empty(),
                "Invalid call sign in {event}"
            );
            part[&event] = json!({"text":words[i].replace("{seat}",seat),"speed":speed,"cheer":style=="cheer"});
        }
        events.push(event);
        Ok(())
    };
    for key in names(table, "common")? {
        call(key, key.into(), "")?;
    }
    for group in names(table, "groups")? {
        for (i, number) in names(table, "numbers")?.into_iter().enumerate() {
            for key in names(table, "addressed")? {
                call(
                    key,
                    format!("{key} {group} {}", i + 1),
                    &format!("{group} {number}"),
                )?;
            }
        }
    }
    let mut confirmations = Vec::new();
    let mut alerts = Vec::new();
    for (name, clip) in table.as_object().context("Invalid dialogue")? {
        let Some(key) = name.strip_suffix(".clip") else {
            continue;
        };
        let stem = clip.as_str().context("Missing clip name")?;
        ensure!(
            !stem.is_empty() && stem.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'-'),
            "Invalid clip name {stem}"
        );
        let clips = match table[format!("{key}.scope")].as_str() {
            Some("entity") => &mut confirmations,
            Some("shared") => &mut alerts,
            _ => anyhow::bail!("Invalid audio scope for {stem}"),
        };
        clips.push(json!({
            "clip":clip, "text":table[format!("{key}.words")],
            "voice":table[format!("{key}.voice")], "speed":table[format!("{key}.speed")]
        }));
    }
    Ok(
        json!({"events":events,"voices":voices,"scripts":scripts,"confirmations":confirmations,"alerts":alerts}),
    )
}

fn dialog(session: &mut Session, outputs: &Outputs) -> Result<Value> {
    let source = outputs.root.join(ROOT).join("PilotDialog.mo");
    session.add_document(&source.to_string_lossy(), &fs::read_to_string(&source)?)?;
    let plan = script(&flight::recording_table(session, COMPONENT)?)?;
    if outputs.includes(Host::Web) || outputs.includes(Host::PackAssets) {
        outputs.write(
            "packages/lab/generated/pilot-dialog.json",
            serde_json::to_vec(&plan)?,
        )?;
    }
    Ok(plan)
}

fn assets(plan: &Value) -> Result<Vec<String>> {
    let mut paths = Vec::new();
    for layer in ["start", "idle", "dry", "burner"] {
        paths.push(format!("Entities/F16/Resources/Audio/engine-{layer}.opus"));
    }
    for (field, dir) in [
        ("alerts", "Resources/Audio/Effects"),
        ("confirmations", "Entities/F16/Resources/Audio"),
    ] {
        for row in plan[field].as_array().context("missing alerts")? {
            let stem = row["clip"].as_str().context("missing alert clip")?;
            paths.push(format!("{dir}/{stem}.opus"));
        }
    }
    let cast = names(plan, "voices")?;
    ensure!(!cast.is_empty(), "No pilot voices");
    for voice in cast {
        ensure!(
            voice
                .bytes()
                .all(|c| c.is_ascii_alphanumeric() || c == b'_'),
            "Invalid voice {voice}"
        );
        paths.push(format!(
            "Entities/F16/Resources/Audio/com2-{}.opus",
            voice.replace('_', "-")
        ));
    }
    let mut files = std::collections::BTreeSet::new();
    ensure!(
        paths
            .iter()
            .all(|path| files.insert(path.rsplit('/').next())),
        "Duplicate recording filename"
    );
    Ok(paths)
}

pub(super) fn render(session: &mut Session, outputs: &Outputs) -> Result<String> {
    let plan = dialog(session, outputs)?;
    let paths = assets(&plan)?;
    if outputs.includes(Host::View) {
        outputs.write(
            "crates/rumoca-lab/src/audio/generated/recording_paths.rs",
            format!("&{paths:?}"),
        )?;
    }
    #[cfg(feature = "recordings")]
    return publish(session, outputs, &plan, &paths);
    #[cfg(not(feature = "recordings"))]
    Ok(String::new())
}

#[cfg(any(feature = "recordings", test))]
fn cues(bytes: &[u8], takes: usize) -> Result<Vec<usize>> {
    let points: Vec<usize> = serde_json::from_slice(bytes)?;
    ensure!(
        points.len() == takes + 1
            && points.first() == Some(&0)
            && points.windows(2).all(|p| p[1].saturating_sub(p[0]) >= 22),
        "Expected {takes} complete takes"
    );
    Ok(points)
}

#[cfg(feature = "recordings")]
fn publish(
    session: &mut Session,
    outputs: &Outputs,
    plan: &Value,
    paths: &[String],
) -> Result<String> {
    let directory = pack::prepare(session, outputs, plan)?;
    let mut registry = String::from("&[\n");
    for path in paths {
        let file = path.rsplit('/').next().context("missing recording name")?;
        let relative = format!("RumPakStd/{path}");
        let output = format!("modelica/packs/{relative}");
        outputs.write(&output, fs::read(directory.join(file))?)?;
        registry.push_str(&format!(
            "(\"{relative}\",include_bytes!(concat!(env!(\"OUT_DIR\"),\"/{output}\"))),\n"
        ));
    }
    let events = names(plan, "events")?;
    let mut voices = Vec::new();
    for voice in names(plan, "voices")? {
        let file = format!("com2-{}.opus", voice.replace('_', "-"));
        let index = fs::read(directory.join(&file).with_extension("json"))?;
        let cue = cues(&index, events.len()).with_context(|| file.clone())?;
        voices.push(json!({"clip":format!("audio/{file}"),"cue":cue}));
    }
    if outputs.includes(Host::View) {
        registry.push_str("]\n");
        outputs.write(
            "crates/rumoca-lab/src/audio/generated/recordings.rs",
            registry,
        )?;
    }
    let banks = serde_json::to_string(&json!({(COMPONENT): {"events":events,"voices":voices}}))?;
    if outputs.includes(Host::Bevy) {
        outputs.write("packages/lab/viewer/generated/radio-banks.json", &banks)?;
    }
    Ok(banks)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn handset_ticks_cover_each_take_in_order() {
        assert_eq!(cues(b"[0,40,100]", 2).unwrap(), [0, 40, 100]);
        for bad in ["[0,40]", "[0,40,35]", "[0,40,41]", "[5,40,100]"] {
            assert!(cues(bad.as_bytes(), 2).is_err());
        }
    }
}
