// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Project the training declarations of all installed source packs.
use crate::{Outputs, gui};
use anyhow::{Context, Result, ensure};
use rumoca_compile::{Session, codegen::render_flat_template_with_name};
use serde_json::Value;
use std::{collections::BTreeSet, fs, path::Path};

const TASK: &str = "modelica/Rumoca/ReinforcementLearning/TrainingTask.mo";
const TEMPLATE: &str = include_str!("../../../packages/lab/gui-training-tasks.json.jinja");

pub(super) fn render(outputs: &Outputs) -> Result<()> {
    let data = catalog(&outputs.root)?;
    outputs.write("packages/lab/viewer/generated/training-tasks.json", data)
}

fn catalog(root: &Path) -> Result<String> {
    let mut session = Session::default();
    let path = root.join(TASK);
    session.add_document(&path.to_string_lossy(), &fs::read_to_string(&path)?)?;
    // Component names are local to their packs. Only task IDs must be globally unique.
    let mut tasks = Vec::new();
    for name in gui::pack_classes(root, &mut session, "TrainingTasks")? {
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery(&name)
            .map_err(anyhow::Error::msg)?;
        let data = render_flat_template_with_name(&flat, TEMPLATE, &name)
            .with_context(|| format!("Expected literal task fields in {name}"))?;
        tasks.extend(serde_json::from_str::<Vec<Value>>(&data)?);
    }
    validate(&tasks)?;
    Ok(serde_json::to_string_pretty(&tasks)?)
}

fn validate(tasks: &[Value]) -> Result<()> {
    let mut ids = BTreeSet::new();
    for task in tasks {
        ensure!(task["reference"].is_boolean(), "Invalid reference marker");
        let id = task["id"].as_str().context("Missing training task ID")?;
        ensure!(
            (1..=64).contains(&id.len())
                && id.as_bytes()[0].is_ascii_lowercase()
                && id
                    .bytes()
                    .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-'),
            "Invalid training task ID {id:?}"
        );
        ensure!(ids.insert(id), "Duplicate training task ID {id}");
        ensure!(
            task["model"].as_str().is_some_and(|name| {
                name.contains('.') && rumoca_core::is_plain_class_path(name)
            }),
            "Expected a qualified entity class for training task {id}"
        );
        for key in [
            "kind",
            "name",
            "world",
            "title",
            "method",
            "engine",
            "description",
        ] {
            ensure!(
                task[key].as_str().is_some_and(|s| !s.trim().is_empty()),
                "Missing {key} for training task {id}"
            );
        }
        ensure!(
            task["steps"].as_u64().is_some_and(|n| n > 0),
            "Invalid rollout length for training task {id}"
        );
        for key in ["dt", "rewardScale"] {
            if key == "rewardScale" && task.get(key).is_none() {
                continue;
            }
            ensure!(
                task[key].as_f64().is_some_and(|n| n.is_finite() && n > 0.0),
                "Invalid {key} for training task {id}"
            );
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn standard_tasks_have_decision_units_and_distinct_walking_scores() -> Result<()> {
        let rows: Vec<Value> = serde_json::from_str(&catalog(&crate::workspace())?)?;
        for (id, steps, scale) in [
            ("pollen", 24, None),
            ("walker", 8, Some(0.12)),
            ("walker-ppo", 8, Some(0.12)),
            ("g1-carry", 64, Some(0.14)),
            ("agibot-carry", 64, Some(0.14)),
        ] {
            let task = rows.iter().find(|row| row["id"] == id).context(id)?;
            assert_eq!(task["reference"], id == "pollen", "{id}");
            assert_eq!(task["steps"], steps, "{id}");
            assert_eq!(task["dt"], 0.02, "{id}");
            assert_eq!(
                task.get("rewardScale"),
                scale.map(Value::from).as_ref(),
                "{id}"
            );
        }
        Ok(())
    }

    /// A project root with the task record, the standard pack's tasks and a `Local` pack
    /// whose tasks are `source`, with the path of that declaration.
    fn root_with_local_pack(source: &str) -> Result<(tempfile::TempDir, std::path::PathBuf)> {
        let dir = tempfile::tempdir()?;
        for file in [TASK, "modelica/packs/RumPakStd/TrainingTasks.mo"] {
            let dest = dir.path().join(file);
            fs::create_dir_all(dest.parent().unwrap())?;
            fs::copy(crate::workspace().join(file), dest)?;
        }
        let path = dir.path().join("modelica/packs/Local/TrainingTasks.mo");
        fs::create_dir_all(path.parent().unwrap())?;
        fs::write(&path, source)?;
        Ok((dir, path))
    }

    /// The task the user guide publishes is read like the task of any pack.
    #[test]
    fn guide_training_task_is_published_like_a_pack_task() -> Result<()> {
        let page = fs::read_to_string(
            crate::workspace().join("docs/user-guide/src/simulation/policy-training.md"),
        )?;
        let source: String = page
            .lines()
            .skip_while(|line| *line != "```modelica,fragment,context-training-task")
            .skip(1)
            .take_while(|line| !line.starts_with("```"))
            .flat_map(|line| [line, "\n"])
            .collect();
        ensure!(
            !source.is_empty(),
            "the guide lost its training task excerpt"
        );
        let (dir, _) = root_with_local_pack(&source)?;
        let rows: Vec<Value> = serde_json::from_str(&catalog(dir.path())?)?;
        let task = rows
            .iter()
            .find(|row| row["id"] == "cart-balance")
            .context("guide task")?;
        assert_eq!(task["kind"], "native");
        assert_eq!(task["model"], "Local.Entities.Cart.Plant");
        assert_eq!(task["steps"], 16);
        assert_eq!(task["dt"], 0.02);
        assert_eq!(task.get("rewardScale"), None);
        Ok(())
    }

    #[test]
    fn discover_tasks_from_an_additional_pack_and_reject_conflicting_ids() -> Result<()> {
        let source = r#"within Local;
model TrainingTasks
  constant Rumoca.ReinforcementLearning.TrainingTask walker(
    id="local-balance", entity="Local.Robot", name="Robot", world="Workshop",
    title="Balance", method="PPO", engine="Local", description="Remain upright.",
    steps=12, dt=1, rewardScale=2);
end TrainingTasks;"#;
        let (dir, path) = root_with_local_pack(source)?;
        let root = dir.path();
        let rows: Vec<Value> = serde_json::from_str(&catalog(root)?)?;
        assert!(rows.iter().any(|row| row["id"] == "walker"));
        let task = rows
            .iter()
            .find(|row| row["id"] == "local-balance")
            .context("local task")?;
        assert_eq!(task["kind"], "native");
        assert_eq!(task["model"], "Local.Robot");
        assert_eq!(task["steps"], 12);
        assert_eq!(task["dt"], 1);
        assert_eq!(task["rewardScale"], 2);
        for (from, to, expected) in [
            ("Local.Robot", "Local .Robot?", "qualified entity class"),
            ("local-balance", "0bad", "Invalid training task ID"),
            ("steps=12", "steps=0", "Invalid rollout length"),
            ("dt=1", "dt=0", "Invalid dt"),
            (
                "local-balance",
                "walker",
                "Duplicate training task ID walker",
            ),
        ] {
            fs::write(&path, source.replace(from, to))?;
            let error = catalog(root).unwrap_err().to_string();
            assert!(error.contains(expected), "{error}");
        }
        Ok(())
    }
}
